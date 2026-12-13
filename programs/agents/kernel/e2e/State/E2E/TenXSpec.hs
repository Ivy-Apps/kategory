-- | The e2e scenarios of #360 on the built @state@ binary: the 10x lead and its children.
module State.E2E.TenXSpec (spec) where

import Concurrently (bothAtOnce)
import Control.Monad (replicateM_, void, (<=<))
import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Payload.Upcast (shipped)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Text.IO qualified as Text
import Data.Traversable (for)
import Database.SQLite.Simple qualified as SQLite
import Effects.Log (projected)
import Effects.Store.Connection (Durability (Unsynced), withStore)
import Effects.Store.Events qualified as Store
import Effects.Store.Projected (projectionRows, projectionTables)
import State.Category.Flow (AgentRole, qualify)
import State.Category.Fuel (Fuel (Low))
import State.Category.Graph (Node (At), OpenGraph (..), Place (..), placeName)
import State.Category.Step (stateNameText)
import State.Cli.Shell.World (
    childHandback,
    keeping,
    nextIn,
    oneSliceTranscript,
    ownWorktreeNamed,
    plantedReviewers,
    ready,
    reviewed,
    reviewerRole,
    simplified,
 )
import State.Cli.View qualified as View
import State.E2E.Drive
import State.E2E.Harness
import State.Golden (golden)
import State.Review.Handback (ReviewBlock (..), exampleBlock, parseBlock)
import State.Role (flowText, graphOf, roleText, runnerRole)
import State.Run.Event (Base (OnEpic), FlowName (..), Task (..))
import State.Run.Event qualified as Event
import State.Run.EventGen (epicNamed)
import State.Run.Fold qualified as Fold
import State.Run.RunGen (
    breakdownArgs,
    plainTask,
    refinedTranscript,
    resumeTail,
    roundTask,
    taskAddArgs,
 )
import State.Step.Artifact (shellPath)
import State.Step.Fan (breakdownName, fanOuts)
import System.Directory (
    canonicalizePath,
    createDirectory,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    emptyPermissions,
    findExecutable,
    getPermissions,
    removeFile,
    setOwnerExecutable,
    setPermissions,
 )
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (
    Spec,
    around,
    describe,
    expectationFailure,
    it,
    runIO,
    shouldBe,
    shouldContain,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "the state binary" $ do
    bin <- runIO (getEnv "STATE_BIN")
    hookBin <- runIO (getEnv "STATE_HOOK_BIN")
    around withRepo $ do
        it
            "records a child's parent run, and the store lists it among the parent's children"
            $ \repo -> do
                parent <- tenXAtFanOut bin repo
                w1 <- worktree repo "w1"
                child <- childRun bin w1 parent "n1" "t1"
                listed <-
                    withStore
                        Unsynced
                        (storeOf repo)
                        (projected shipped)
                        (`Store.children` parent)
                listed `shouldBe` Right [child]

        it
            "answers one direct child's question from the architect's run, which forwards a Design; only that child resumes, its sibling runs on unaffected"
            $ \repo -> do
                parent <- startedIn bin repo ["--notes", repo.notes, "--flow", "architect"]
                w1 <- worktree repo "w1"
                w2 <- worktree repo "w2"
                asking <- directChild bin w1 parent "n1"
                sibling <- directChild bin w2 parent "n2"
                qid <- askedQid bin w1 "Design" ["which", "store?"]
                waiting <- succeeded =<< state bin w1 ["next"]
                moved <- succeeded =<< state bin w2 ["record", "fuel.set", "low"]
                siblingAsked <- succeeded =<< state bin w2 ["next"]
                pending <- succeeded =<< state bin repo ["pending"]

                _ <- succeeded =<< state bin repo ["answer", Text.unpack qid, "postgres"]
                resumed <- succeeded =<< state bin w1 ["next"]
                siblingRuled <- succeeded =<< state bin w2 ["next"]
                shownAsking <- succeeded =<< state bin w1 ["show"]
                shownSibling <- succeeded =<< state bin w2 ["show"]
                listed <-
                    withStore
                        Unsynced
                        (storeOf repo)
                        (projected shipped)
                        (`Store.children` parent)

                listed `shouldBe` Right [asking, sibling]
                take 1 waiting
                    `shouldSatisfy` all ("HANDBACK NEEDS_DECISION Design " `Text.isPrefixOf`)
                recorded moved `shouldBe` ["fuel.set -> gather"]
                pending `shouldSatisfy` mentions qid
                take 1 resumed `shouldBe` ["RUN state record fuel.set <fuel>"]
                shownAsking `shouldSatisfy` mentions (qid <> " Design: which store? - postgres")
                siblingRuled `shouldBe` siblingAsked
                shownSibling `shouldSatisfy` (not . mentions qid)

        describe "the 10x" $ do
            it
                "rules one child's question, forwards the other's Security question, and resumes both"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    w1 <- worktree repo "w1"
                    w2 <- worktree repo "w2"
                    c1 <- childRun bin w1 parent "n1" "t1"
                    c2 <- childRun bin w2 parent "n2" "t2"
                    q1 <- Text.unpack <$> askedQid bin w1 "Design" ["which", "store?"]
                    q2 <- Text.unpack <$> askedQid bin w2 "Security" ["token", "in", "env?"]
                    _ <-
                        succeeded
                            =<< state
                                bin
                                repo
                                ["rule", q1, "--answer", "postgres", "--why", "already used", "--cost", "none"]
                    unfounded <-
                        state
                            bin
                            repo
                            ["rule", q2, "--answer", "yes", "--why", "fine", "--cost", "none"]
                    unfounded.code `shouldBe` 2
                    _ <- succeeded =<< state bin repo ["forward", q2]
                    first <- succeeded =<< state bin repo ["next"]
                    take 1 first
                        `shouldBe` [ "RESUME "
                                        <> c1
                                        <> " with the answer to "
                                        <> Text.pack q1
                                        <> ": postgres"
                                        <> resumeTail c1
                                   ]
                    _ <- succeeded =<< state bin repo ["record", "resumed", Text.unpack c1]
                    userHolds <- succeeded =<< state bin repo ["next"]
                    map
                        (("ASK Security " <> Text.pack q2 <> ": token in env? - ") `Text.isPrefixOf`)
                        (take 1 userHolds)
                        `shouldBe` [True]
                    _ <- succeeded =<< state bin repo ["answer", q2, "use", "a", "vault"]
                    second <- succeeded =<< state bin repo ["next"]
                    take 1 second
                        `shouldBe` [ "RESUME "
                                        <> c2
                                        <> " with the answer to "
                                        <> Text.pack q2
                                        <> ": use a vault"
                                        <> resumeTail c2
                                   ]
                    _ <- succeeded =<< state bin repo ["record", "resumed", Text.unpack c2]
                    twice <- state bin repo ["record", "resumed", Text.unpack c2]
                    twice.code `shouldBe` 2
                    -- Each answer was written down to the child that asked it.
                    shown1 <- succeeded =<< state bin w1 ["show"]
                    shown2 <- succeeded =<< state bin w2 ["show"]
                    shown1
                        `shouldSatisfy` mentions (Text.pack q1 <> " Design: which store? - postgres")
                    shown2
                        `shouldSatisfy` mentions (Text.pack q2 <> " Security: token in env? - use a vault")
                    -- The child's own answer, the same, adds nothing; another is refused.
                    _ <-
                        succeeded
                            =<< state bin w1 ["answer", q1, "postgres", "--by", Text.unpack parent]
                    other <- state bin w1 ["answer", q1, "sqlite", "--by", Text.unpack parent]
                    other.code `shouldBe` 2
                    relay bin repo ["HANDBACK READY " <> prUrl, "Run: " <> c1]
                    third <- succeeded =<< state bin repo ["next"]
                    take 1 third
                        `shouldBe` ["AWAIT children: tasks t2 - end your turn; each hand-back wakes you"]

            it
                "runs a parked task again once its child is resumed, and takes that child's hand-back"
                $ \repo -> do
                    parent <- startedIn bin repo ["--notes", repo.notes, "--flow", "10x"]
                    -- The only task: parked, it would settle the fan-out.
                    for_
                        (brokenDownTo [plainTask "t1" []] <> [["record", "spawning", "t1"]])
                        (succeeded <=< state bin repo)
                    w1 <- worktree repo "w1"
                    c1 <- childRun bin w1 parent "n1" "t1"
                    for_
                        [ ["record", "task", "t1", "parked", "its", "agent", "is", "lost"]
                        , ["record", "resumed", Text.unpack c1]
                        ]
                        (succeeded <=< state bin repo)
                    -- Parking settled the fan-out; the resume reopened it, to await its child.
                    awaited <- succeeded =<< state bin repo ["next"]
                    take 1 awaited
                        `shouldBe` ["AWAIT children: tasks t1 - end your turn; each hand-back wakes you"]
                    relay bin repo ["HANDBACK READY " <> prUrl, "Run: " <> c1]

            it "writes every ruling down to a child that asked two questions" $ \repo -> do
                parent <- tenXAtFanOut bin repo
                w1 <- worktree repo "w1"
                c1 <- childRun bin w1 parent "n1" "t1"
                q1 <- askedQid bin w1 "Design" ["which", "store?"]
                q2 <- askedQid bin w1 "Design" ["which", "queue?"]
                for_ [(q1, "postgres"), (q2, "kafka")] $ \(qid, answer) ->
                    succeeded
                        =<< state
                            bin
                            repo
                            ["rule", Text.unpack qid, "--answer", answer, "--why", "fine", "--cost", "none"]
                shown <- succeeded =<< state bin w1 ["show"]
                resumed <- succeeded =<< state bin repo ["next"]
                map
                    (`mentions` shown)
                    [ q1 <> " Design: which store? - postgres"
                    , q2 <> " Design: which queue? - kafka"
                    ]
                    `shouldBe` [True, True]
                -- Resumed once, with its latest question's answer: the earlier one is in its log.
                take 1 resumed
                    `shouldBe` ["RESUME " <> c1 <> " with the answer to " <> q2 <> ": kafka" <> resumeTail c1]

            it "asks the user its own breakdown Confirm, and refuses to rule on it" $ \repo -> do
                _ <- startedIn bin repo ["--notes", repo.notes, "--flow", "10x"]
                for_
                    [["override", "confirm", "the", "plan", "is", "written"]]
                    (succeeded <=< state bin repo)
                asked <-
                    succeeded
                        =<< state bin repo ["ask", "--kind", "Confirm", "start", "the", "breakdown?"]
                asked `shouldSatisfy` mentions "ASK user"
                ruled <-
                    state
                        bin
                        repo
                        [ "rule"
                        , Text.unpack (Text.drop (Text.length "asked ") (Text.concat (take 1 asked)))
                        , "--answer"
                        , "yes"
                        , "--why"
                        , "fits"
                        , "--cost"
                        , "none"
                        ]
                ruled.code `shouldBe` 2

            it "rules a child's task-plan Confirm" $ \repo -> do
                parent <- tenXAtFanOut bin repo
                w1 <- worktree repo "w1"
                c1 <- childRun bin w1 parent "n1" "t1"
                qid <- askedQid bin w1 "Confirm" ["the", "plan", "holds?"]
                _ <-
                    succeeded
                        =<< state
                            bin
                            repo
                            [ "rule"
                            , Text.unpack qid
                            , "--answer"
                            , "confirmed"
                            , "--why"
                            , "fits t1"
                            , "--cost"
                            , "none"
                            ]
                resume <- succeeded =<< state bin repo ["next"]
                take 1 resume
                    `shouldBe` [ "RESUME "
                                    <> c1
                                    <> " with the answer to "
                                    <> qid
                                    <> ": confirmed"
                                    <> resumeTail c1
                               ]

            it "refuses a task added with no base, naming the option" $ \repo -> do
                _ <- tenXAtFanOut bin repo
                baseless <-
                    state
                        bin
                        repo
                        ["task", "add", "fix", "Fix", "--branch", "fix", "--fuel", "balanced"]
                (baseless.code, baseless.err) `shouldSatisfy` \(code, err) -> code == 2 && mentions "--base" err

            it
                "breaks down by a task add each, then changes and drops a task, and show prints the plan"
                $ \repo -> do
                    run <- tenXAtFanOut bin repo
                    for_
                        [
                            [ "task"
                            , "change"
                            , "t2"
                            , "--title"
                            , "Task two"
                            , "--after"
                            , "none"
                            , "--qa"
                            , "yes"
                            ]
                        , taskAdd (plainTask "t3" ["t2"])
                        , ["task", "drop", "t1"]
                        ]
                        (succeeded <=< state bin repo)
                    shown <- succeeded =<< state bin repo ["show"]
                    resumed <- succeeded =<< state bin repo ["resume"]
                    brief <- succeeded =<< state bin repo ["brief", "engineer", "--task", "t2"]
                    events <-
                        eventsOf
                            ["task_added", "task_changed", "task_dropped", "breakdown.done"]
                            repo
                            run
                    ( filter ("task t" `Text.isInfixOf`) shown
                        , [ Text.words line
                          | line <- resumed
                          , any (`Text.isPrefixOf` Text.strip line) ["t1 ", "t2 ", "t3 "]
                          ]
                        , take 2 brief
                        , map fst events
                        )
                        `shouldBe` ( ["task t2: not started, tries 0", "task t3: not started, tries 0"]
                                   ,
                                       [ ["t2", "planned", "no", "on_default", "-", "-", "-"]
                                       , ["t3", "planned", "no", "on_default", "-", "-", "-", "after", "t2"]
                                       ]
                                   , ["Task: t2", "Title: Task two"]
                                   ,
                                       [ "task_added"
                                       , "task_added"
                                       , "breakdown.done"
                                       , "task_changed"
                                       , "task_added"
                                       , "task_dropped"
                                       ]
                                   )

            it "adds a task mid-run and spawns it" $ \repo -> do
                _ <- tenXAtFanOut bin repo
                _ <- succeeded =<< state bin repo (taskAdd (plainTask "fix" []))
                _ <- succeeded =<< state bin repo ["record", "spawning", "t1"]
                spawn <- succeeded =<< state bin repo ["next"]
                take 1 spawn `shouldBe` ["SPAWN engineer --task fix background: yes"]

            it
                "spawns a task once: next waits on it from the recorded spawn, before the child starts"
                $ \repo -> do
                    _ <- tenXAtFanOut bin repo
                    spawn <- succeeded =<< state bin repo ["next"]
                    take 1 spawn `shouldBe` ["SPAWN engineer --task t1 background: yes"]
                    _ <- succeeded =<< state bin repo ["record", "spawning", "t1"]
                    waits <- succeeded =<< state bin repo ["next"]
                    take 1 waits
                        `shouldBe` ["AWAIT children: tasks t1 - end your turn; each hand-back wakes you"]
                    twice <- state bin repo ["record", "spawning", "t1"]
                    twice.code `shouldBe` 2

            it
                "records a child's stop in its run once, a repeated next adding nothing, and triages it"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    w1 <- worktree repo "w1"
                    c1 <- childRun bin w1 parent "n1" "t1"
                    _ <- succeeded =<< state bin w1 ["stop", "failed", "no", "access"]
                    once <- logLines bin repo
                    _ <- succeeded =<< state bin w1 ["next"]
                    again <- logLines bin repo
                    triage <- succeeded =<< state bin repo ["next"]
                    again `shouldBe` once
                    take 1 triage
                        `shouldBe` [ "RUN state retry t1 --why <why> | state retry t1 --reopen --why <why> | state ask --kind <kind> --from "
                                        <> c1
                                        <> " <question> - triage: FAILED no access"
                                   ]

            it
                "leaves a child's recorded hand-back be once its parent moved past the fan-out"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    writeFile repo.prJson (pullRequest True "OPEN")
                    w1 <- worktree repo "w1"
                    _ <- childRun bin w1 parent "n1" "t1"
                    for_
                        [ ["override", "await_ci", "the", "test", "starts", "here"]
                        , ["record", "await_ci.green"]
                        , ["record", "ready.done", prUrlString]
                        , ["record", "gaps.done"]
                        ]
                        (succeeded <=< state bin w1)
                    _ <- succeeded =<< state bin w1 ["next"]
                    _ <-
                        succeeded
                            =<< state bin repo ["record", "task", "t2", "parked", "out", "of", "scope"]
                    _ <- succeeded =<< state bin repo ["next"]
                    once <- logLines bin repo
                    again <- succeeded =<< state bin w1 ["next"]
                    after <- logLines bin repo
                    (after, filter (Text.isPrefixOf "parent: ") again) `shouldBe` (once, [])

            it
                "tells a child its parent off the fan-out refused its hand-back, and the parent's next names it back there"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    writeFile repo.prJson (pullRequest True "OPEN")
                    w1 <- worktree repo "w1"
                    c1 <- childRun bin w1 parent "n1" "t1"
                    for_
                        [ ["override", "await_ci", "the", "test", "starts", "here"]
                        , ["record", "await_ci.green"]
                        , ["record", "ready.done", prUrlString]
                        , ["record", "gaps.done"]
                        ]
                        (succeeded <=< state bin w1)
                    _ <-
                        succeeded
                            =<< state
                                bin
                                repo
                                ["override", "breakdown", "the", "test", "leaves", "the", "fan-out"]
                    refused <- succeeded =<< state bin w1 ["next"]
                    _ <-
                        succeeded =<< state bin repo ["override", "engineers", "the", "test", "returns"]
                    named <- succeeded =<< state bin repo ["next"]
                    refused `shouldSatisfy` mentions "parent: "
                    take 1 named `shouldBe` ["RUN state handback engineer"]
                    named
                        `shouldContain` [ "    state handback engineer - child "
                                            <> c1
                                            <> " ended, its hand-back unrecorded: pipe it in"
                                        ]

            it "triages a child's stop before it retries the task" $ \repo -> do
                parent <- tenXAtFanOut bin repo
                w1 <- worktree repo "w1"
                c1 <- childRun bin w1 parent "n1" "t1"
                relay bin repo ["HANDBACK BLOCKED no access to the registry", "Run: " <> c1]
                triage <- succeeded =<< state bin repo ["next"]
                take 1 triage
                    `shouldBe` [ "RUN state retry t1 --why <why> | state retry t1 --reopen --why <why> | state ask --kind <kind> --from "
                                    <> c1
                                    <> " <question> - triage: BLOCKED no access to the registry"
                               ]
                qid <-
                    askedQid
                        bin
                        repo
                        "Stuck"
                        ["--from", Text.unpack c1, "retry", "with", "a", "token?"]
                _ <-
                    succeeded
                        =<< state
                            bin
                            repo
                            [ "rule"
                            , Text.unpack qid
                            , "--answer"
                            , "retry"
                            , "--why"
                            , "first try"
                            , "--cost"
                            , "one try"
                            ]
                retry <- succeeded =<< state bin repo ["next"]
                take 1 retry `shouldBe` ["SPAWN engineer --task t1 background: yes"]

            it
                "offers a child's Stuck question no forward to the user once the plan is confirmed, and refuses one"
                $ \repo -> do
                    parent <- startedIn bin repo ["--notes", repo.notes, "--flow", "10x"]
                    for_
                        ( ["override", "confirm", "the", "plan", "is", "written"]
                            : ["record", "confirm.confirmed"]
                            : drop 1 (brokenDownTo [plainTask "t1" []])
                        )
                        (succeeded <=< state bin repo)
                    w1 <- worktree repo "w1"
                    c1 <- childRun bin w1 parent "n1" "t1"
                    relay bin repo ["HANDBACK BLOCKED no access to the registry", "Run: " <> c1]
                    qid <- askedQid bin repo "Stuck" ["--from", Text.unpack c1, "retry?"]
                    triage <- succeeded =<< state bin repo ["next"]
                    forward <- state bin repo ["forward", Text.unpack qid]
                    take 1 triage
                        `shouldBe` [ "RUN state rule "
                                        <> qid
                                        <> " --answer <answer> --why <why> --cost <cost> - Stuck "
                                        <> qid
                                        <> ": retry?"
                                   ]
                    (forward.code, take 1 forward.err)
                        `shouldBe` ( 2
                                   ,
                                       [ "state forward: a forward of Stuck to the user - the plan is confirmed: this run rules on it, the user reviews the PR"
                                       ]
                                   )

            it "retries a stopped child's task under a fresh notes dir, once" $ \repo -> do
                parent <- startedIn bin repo ["--notes", repo.notes, "--flow", "10x"]
                for_
                    (brokenDownTo [(plainTask "t1" []) {repo = Just (Event.Repo "o" "r")}])
                    (succeeded <=< state bin repo)
                first <- succeeded =<< state bin repo ["brief", "engineer", "--task", "t1"]
                w1 <- worktree repo "w1"
                c1 <- childRun bin w1 parent "n1" "t1"
                relay bin repo ["HANDBACK BLOCKED no access to the registry", "Run: " <> c1]
                retry <-
                    succeeded =<< state bin repo ["retry", "t1", "--why", "the token is set now"]
                spawn <- succeeded =<< state bin repo ["next"]
                w2 <- worktree repo "w2"
                c2 <- childRun bin w2 parent "n2" "t1"
                relay bin repo ["HANDBACK BLOCKED no access still", "Run: " <> c2]
                capped <- state bin repo ["retry", "t1", "--why", "once more"]
                triage <- succeeded =<< state bin repo ["next"]
                first
                    `shouldSatisfy` mentions ("state init --notes /tmp/engineer-o-r-t1/ --parent " <> parent)
                retry
                    `shouldSatisfy` mentions ("state init --notes /tmp/engineer-o-r-t1-t2/ --parent " <> parent)
                take 1 spawn `shouldBe` ["SPAWN engineer --task t1 background: yes"]
                (capped.code, take 1 capped.err)
                    `shouldBe` ( 2
                               ,
                                   [ "state retry: task t1 - 2 tries (children and reopens), its one retry is spent"
                                   ]
                               )
                take 1 triage
                    `shouldBe` [ "RUN state ask --kind <kind> --from "
                                    <> c2
                                    <> " <question> - triage: BLOCKED no access still"
                               ]

            it
                "reopens each stopped child of a stopped and reopened lead once, under its id"
                $ \repo -> do
                    (parent, children) <-
                        stoppedChildren bin hookBin repo ["k3", "k8", "p3", "p4", "p6", "p8", "p9"]
                    reopened <- for children $ \child ->
                        succeeded =<< state bin repo (reopenOf child.task)
                    childRows <- for children $ \child -> dumpOf bin child.at child.run
                    lead <- dumpOf bin repo parent
                    next <- succeeded =<< state bin repo ["next"]
                    ( [ mentions ("state init --resume " <> child.run) out
                        | (child, out) <- zip children reopened
                        ]
                        , map (length . filter ("\"reopened\"" `Text.isInfixOf`)) childRows
                        , [ child.run
                          | child <- children
                          , any
                                (\row -> "\"resumed\"" `Text.isInfixOf` row && child.run `Text.isInfixOf` row)
                                lead
                          ]
                        , take 1 next
                        )
                        `shouldBe` ( map (const True) children
                                   , map (const 1) children
                                   , map (.run) children
                                   , take
                                        1
                                        [ "RESUME "
                                            <> child.run
                                            <> " reopened: a fresh engineer with its spawn prompt"
                                            <> resumeTail child.run
                                        | child <- children
                                        ]
                                   )

            it
                "rejoins a reopened child where it stopped, and refuses it a second reopen of its own"
                $ \repo -> do
                    (_, [child]) <- stoppedChildren bin hookBin repo ["k3"]
                    _ <- succeeded =<< state bin repo (reopenOf child.task)
                    rejoined <-
                        succeeded =<< state bin child.at ["init", "--resume", Text.unpack child.run]
                    next <- succeeded =<< state bin child.at ["next"]
                    again <-
                        state
                            bin
                            child.at
                            ["init", "--resume", Text.unpack child.run, "--reopen", "once more"]
                    (again.code, drop 1 again.err, take 1 rejoined, next)
                        `shouldBe` ( 2
                                   , ["fix: state init --resume " <> child.run]
                                   , ["resumed " <> child.run]
                                   , child.going
                                   )

            it "holds a reopen run again: it writes nothing and prints the brief" $ \repo -> do
                (_, [child]) <- stoppedChildren bin hookBin repo ["k3"]
                _ <- succeeded =<< state bin repo (reopenOf child.task)
                lead <- logLines bin repo
                own <- length <$> dumpOf bin child.at child.run
                again <- succeeded =<< state bin repo (reopenOf child.task)
                after <-
                    (,) <$> logLines bin repo <*> (length <$> dumpOf bin child.at child.run)
                (mentions ("state init --resume " <> child.run) again, after)
                    `shouldBe` (True, (lead, own))

            it
                "holds a reopen run again after the lead recorded the child resumed: it prints the child's rejoin"
                $ \repo -> do
                    (_, [child]) <- stoppedChildren bin hookBin repo ["k3"]
                    _ <- succeeded =<< state bin repo (reopenOf child.task)
                    _ <- succeeded =<< state bin repo ["record", "resumed", Text.unpack child.run]
                    lead <- logLines bin repo
                    again <- succeeded =<< state bin repo (reopenOf child.task)
                    after <- logLines bin repo
                    ( mentions ("state init --resume " <> child.run) again
                        , mentions "state init --notes" again
                        , after
                        )
                        `shouldBe` (True, False, lead)

            it
                "reopens a stopped child whose stop the lead asked as Stuck first, as record resumed's fix says"
                $ \repo -> do
                    (_, [child]) <- stoppedChildren bin hookBin repo ["k3"]
                    _ <- askedQid bin repo "Stuck" ["--from", Text.unpack child.run, "reopen?"]
                    fix <- fixOf bin repo ["record", "resumed", Text.unpack child.run]
                    reopened <- succeeded =<< state bin repo (reopenOf child.task)
                    own <- dumpOf bin child.at child.run
                    ( fix
                        , mentions ("state init --resume " <> child.run) reopened
                        , length (filter ("\"reopened\"" `Text.isInfixOf`) own)
                        )
                        `shouldBe` ("state retry k3 --reopen --why <why>", True, 1)

            it "refuses a second reopen once the task's one retry is spent" $ \repo -> do
                (_, [child]) <- stoppedChildren bin hookBin repo ["k3"]
                _ <- succeeded =<< state bin repo (reopenOf child.task)
                _ <-
                    succeeded =<< state bin child.at ["init", "--resume", Text.unpack child.run]
                _ <- succeeded =<< state bin child.at ["stop", "replan", "still", "wrong"]
                capped <- state bin repo (reopenOf child.task)
                (capped.code, take 1 capped.err)
                    `shouldBe` ( 2
                               ,
                                   [ "state retry: task k3 - 2 tries (children and reopens), its one retry is spent"
                                   ]
                               )

            it "refuses a retry of a task with no stopped child to triage" $ \repo -> do
                _ <- childAtWork bin repo
                refused <- state bin repo ["retry", "t1", "--why", "a guess"]
                (refused.code, refused.err)
                    `shouldBe` ( 2
                               ,
                                   [ "state retry: task t1 - no stopped child of it awaits triage"
                                   , "fix: state next"
                                   ]
                               )

            it "lists, after a crash, the child still running and the question pending" $ \repo -> do
                parent <- tenXAtFanOut bin repo
                w1 <- worktree repo "w1"
                w2 <- worktree repo "w2"
                c1 <- childRun bin w1 parent "n1" "t1"
                c2 <- childRun bin w2 parent "n2" "t2"
                qid <- askedQid bin w2 "Design" ["which", "store?"]
                advice <- succeeded =<< state bin repo ["next"]
                qid `shouldSatisfy` ((c2 <> ":") `Text.isPrefixOf`)
                take 1 advice `shouldSatisfy` mentions ("state rule " <> qid)
                advice `shouldContain` ["  task t1: child " <> c1 <> " running, tries 1"]

            it
                "awaits CI a child hands back, then leaves the fan-out once the child is ready"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    writeFile repo.prJson (pullRequest True "OPEN")
                    w1 <- worktree repo "w1"
                    _ <- childRun bin w1 parent "n1" "t1"
                    for_
                        [["override", "await_ci", "the", "test", "starts", "here"]]
                        (succeeded <=< state bin w1)
                    _ <- succeeded =<< state bin w1 ["next"]
                    _ <-
                        succeeded
                            =<< state bin repo ["record", "task", "t2", "parked", "out", "of", "scope"]
                    awaiting <- succeeded =<< state bin repo ["next"]
                    take 1 awaiting
                        `shouldBe` [ciAwaited]
                    for_ [["await_ci.green"], ["ready.done", prUrlString], ["gaps.done"]] $ \argv ->
                        succeeded =<< state bin w1 ("record" : argv)
                    _ <- succeeded =<< state bin w1 ["next"]
                    left <- succeeded =<< state bin repo ["next"]
                    recorded left `shouldBe` []
                    left `shouldSatisfy` mentions "AWAIT merge tasks t1"
                    left
                        `shouldSatisfy` mentions
                            "An epic child merges once reviewed and green, with no approval wait"
                    early <- state bin repo ["record", "merge.done", prUrlString]
                    early.code `shouldBe` 2
                    _ <-
                        succeeded =<< state bin repo ["record", "task", "t1", "merged", prUrlString]
                    done <- succeeded =<< state bin repo ["next"]
                    take 1 done `shouldBe` ["RUN one option below"]
                    done
                        `shouldContain` [ "  options:"
                                        , "    state record merge.done " <> prUrl <> " - on to gaps"
                                        , "    state record merge.next_round - back to gather, the round loop's next round"
                                        ]

            it
                "awaits a finished task's CI after a fixer's push, and leaves the fan-out only once it is in review"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    w1 <- worktree repo "w1"
                    c1 <- childRun bin w1 parent "n1" "t1"
                    _ <-
                        succeeded
                            =<< stateIn
                                bin
                                repo
                                (Text.unpack (Text.unlines ["READY " <> prUrl, "Run: " <> c1]))
                                ["handback", "engineer"]
                    for_
                        [ ["task", "t1", "ci", prUrlString]
                        , ["task", "t2", "parked", "out", "of", "scope"]
                        ]
                        (succeeded <=< state bin repo . ("record" :))
                    waits <- succeeded =<< state bin repo ["next"]
                    (recorded waits, take 1 waits)
                        `shouldBe` ( []
                                   , [ciAwaited]
                                   )
                    _ <-
                        succeeded =<< state bin repo ["record", "task", "t1", "review", prUrlString]
                    left <- succeeded =<< state bin repo ["next"]
                    recorded left `shouldBe` []

            it
                "prints a line per task it can act on: the resume first, then a free task's spawn"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    _ <- succeeded =<< state bin repo (taskAdd (plainTask "fix" []))
                    w1 <- worktree repo "w1"
                    c1 <- childRun bin w1 parent "n1" "t1"
                    qid <- askedQid bin w1 "Confirm" ["the", "plan", "holds?"]
                    _ <-
                        succeeded
                            =<< state
                                bin
                                repo
                                [ "rule"
                                , Text.unpack qid
                                , "--answer"
                                , "confirmed"
                                , "--why"
                                , "fits t1"
                                , "--cost"
                                , "none"
                                ]
                    advice <- succeeded =<< state bin repo ["next"]
                    take 3 advice
                        `shouldBe` [ "RESUME "
                                        <> c1
                                        <> " with the answer to "
                                        <> qid
                                        <> ": confirmed"
                                        <> resumeTail c1
                                   , "SPAWN engineer --task fix background: yes"
                                   , "  at engineers: children at work"
                                   ]

            it "runs from init to done, its child through the engineer flow" $ \repo -> do
                parent <- startedIn bin repo ["--notes", repo.notes, "--flow", "10x"]
                plan <- writtenPlan repo
                for_
                    [ ["gather.enough"]
                    , ["gather/notes.done"]
                    , ["derisk.enough"]
                    , ["derisk/notes.done"]
                    , ["plan.done", plan]
                    , ["skip_refine.run"]
                    , ["simplify_plan.done"]
                    , ["generalize_plan.done"]
                    , ["standards_plan.done"]
                    , ["align_plan.done"]
                    , ["present.done"]
                    , ["confirm.confirmed"]
                    ]
                    (succeeded <=< state bin repo . ("record" :))
                for_
                    [taskAdd ((plainTask "t1" []) {fuel = Low}), ["record", "breakdown.done"]]
                    (succeeded <=< state bin repo)
                spawn <- succeeded =<< state bin repo ["next"]
                take 1 spawn `shouldBe` ["SPAWN engineer --task t1 background: yes"]
                w1 <- worktree repo "w1"
                _ <- childRun bin w1 parent "n1" "t1"
                -- The task's Fuel is the child's from init: it records none.
                child <- driveOn bin w1 (drop 1 trivialPath)
                child `shouldBe` drop 1 trivialTranscript
                merging <- succeeded =<< state bin repo ["next"]
                recorded merging `shouldBe` []
                for_
                    [ ["task", "t1", "merged", prUrlString]
                    , ["merge.done", prUrlString]
                    , ["gaps.done"]
                    ]
                    (succeeded <=< state bin repo . ("record" :))
                done <- succeeded =<< state bin repo ["next"]
                take 1 done `shouldBe` ["DONE " <> prUrl]

            it
                "keeps a round's PR open, loops back to gather with fresh budgets, and respawns the task"
                $ \repo -> do
                    parent <- startedIn bin repo ["--notes", repo.notes, "--flow", "10x"]
                    writeFile repo.prJson (pullRequest True "OPEN")
                    plan <- writtenPlan repo
                    let
                        -- Up to confirm, Max's fifty questions asked.
                        questioned =
                            [ ["gather.enough"]
                            , ["gather/notes.done"]
                            , ["derisk.enough"]
                            , ["derisk/notes.done"]
                            , ["plan.done", plan]
                            , ["skip_refine.run"]
                            , ["simplify_plan.done"]
                            , ["generalize_plan.done"]
                            , ["standards_plan.done"]
                            , ["align_plan.done"]
                            , ["present.done"]
                            ]
                                <> concat (replicate 50 [["confirm.questions"], ["present.done"]])
                        -- A round's task, under a fresh id each round.
                        brokenDownAs task =
                            [taskAdd (roundTask task prUrl), ["record", "breakdown.done"]]
                    for_
                        (questioned <> [["confirm.confirmed"]])
                        (succeeded <=< state bin repo . ("record" :))
                    for_ (brokenDownAs "t1") (succeeded <=< state bin repo)
                    w1 <- worktree repo "w1"
                    _ <- childRun bin w1 parent "n1" "t1"
                    for_
                        [["override", "ready", "the", "test", "starts", "here"]]
                        (succeeded <=< state bin w1)
                    skipped <- succeeded =<< state bin w1 ["next"]
                    recorded skipped `shouldBe` ["ready.skipped -> gaps"]
                    for_ [["record", "gaps.done"], ["next"]] (succeeded <=< state bin w1)
                    merging <- succeeded =<< state bin repo ["next"]
                    recorded merging `shouldBe` []
                    merging
                        `shouldSatisfy` mentions
                            "state record merge.next_round - back to gather, the round loop's next round"
                    for_
                        (["merge.next_round"] : questioned)
                        (succeeded <=< state bin repo . ("record" :))
                    spent <- state bin repo ["record", "confirm.questions"]
                    spent.code `shouldBe` 2
                    _ <- succeeded =<< state bin repo ["record", "confirm.confirmed"]
                    for_ (brokenDownAs "t1r2") (succeeded <=< state bin repo)
                    respawn <- succeeded =<< state bin repo ["next"]
                    take 1 respawn `shouldBe` ["SPAWN engineer --task t1r2 background: yes"]

            it
                "runs another round on a task in review: spawns it under a fresh notes dir, refused while its child runs, kept on READY"
                $ \repo -> do
                    parent <- startedIn bin repo ["--notes", repo.notes, "--flow", "10x"]
                    writeFile repo.prJson (pullRequest True "OPEN")
                    for_
                        (brokenDownTo [(plainTask "t1" []) {repo = Just (Event.Repo "o" "r")}])
                        (succeeded <=< state bin repo)
                    w1 <- worktree repo "w1"
                    _ <- childRun bin w1 parent "n1" "t1"
                    for_
                        [ ["override", "ready", "the", "test", "starts", "here"]
                        , ["record", "ready.done", prUrlString]
                        , ["record", "gaps.done"]
                        ]
                        (succeeded <=< state bin w1)
                    _ <- succeeded =<< state bin w1 ["next"]
                    inReview <- succeeded =<< state bin repo ["next"]
                    recorded inReview `shouldBe` []
                    notPr <-
                        state
                            bin
                            repo
                            ["record", "task", "t1", "round", "https://example.com/o/r/pull/1"]
                    notPr.code `shouldBe` 2
                    _ <- succeeded =<< state bin repo ["record", "task", "t1", "round", prUrlString]
                    spawn <- succeeded =<< state bin repo ["next"]
                    take 1 spawn `shouldBe` ["SPAWN engineer --task t1 background: yes"]
                    brief <- succeeded =<< state bin repo ["brief", "engineer", "--task", "t1"]
                    brief
                        `shouldSatisfy` mentions ("state init --notes /tmp/engineer-o-r-t1-r1/ --parent " <> parent)
                    w2 <- worktree repo "w2"
                    _ <- childRun bin w2 parent "n2" "t1"
                    running <- state bin repo ["record", "task", "t1", "round", prUrlString]
                    running.code `shouldBe` 2
                    for_
                        [["override", "ready", "the", "test", "starts", "here"]]
                        (succeeded <=< state bin w2)
                    skipped <- succeeded =<< state bin w2 ["next"]
                    recorded skipped `shouldBe` ["ready.skipped -> gaps"]
                    for_ [["record", "gaps.done"], ["next"]] (succeeded <=< state bin w2)
                    kept <- succeeded =<< state bin repo ["next"]
                    recorded kept `shouldBe` []
                    shown <- succeeded =<< state bin repo ["show"]
                    shown `shouldSatisfy` mentions ("PR kept " <> prUrl)

            it
                "keeps an epic and its tasks' base, head and delivery, and resume prints them in order"
                $ \repo -> do
                    parent <- startedIn bin repo ["--notes", repo.notes, "--flow", "10x"]
                    _ <-
                        succeeded
                            =<< state
                                bin
                                repo
                                ["epic", "open", "limits", "--repo", "o/r", "--branch", "epic/limits"]
                    _ <-
                        brokenDown
                            bin
                            repo
                            [ (plainTask "t1" []) {base = OnEpic (epicNamed "limits")}
                            , plainTask "t2" ["t1"]
                            ]
                    _ <- succeeded =<< state bin repo ["record", "spawning", "t1"]
                    w1 <- worktree repo "w1"
                    c1 <- childRun bin w1 parent "n1" "t1"
                    relay bin repo ["HANDBACK READY " <> prUrl, "Run: " <> c1]
                    head' <- Text.strip . Text.pack <$> gitOut w1 ["rev-parse", "HEAD"]
                    let epicPr = "https://github.com/o/r/pull/40"
                    for_
                        [ ["record", "task", "head", "t1", Text.unpack head']
                        , ["task", "change", "t2", "--base", "on_task:t1"]
                        , ["record", "task", "t1", "delivered", prUrlString]
                        , ["epic", "ready", "limits", "--pr", epicPr]
                        ]
                        (succeeded <=< state bin repo)
                    resumed <- succeeded =<< state bin repo ["resume"]
                    takeWhile
                        (not . Text.isPrefixOf "child runs:")
                        (dropWhile (/= "owed to the user:") resumed)
                        `shouldBe` [ "owed to the user:"
                                   , "  - merge epic limits (ready_for_review, " <> Text.pack epicPr <> ")"
                                   , "epics:"
                                   , "  limits o/r epic/limits ready_for_review " <> Text.pack epicPr
                                   , "tasks (breakdown " <> parent <> ":5, in breakdown order):"
                                   , "  id  status     at_work  base            pr                             head     child run"
                                   , "  t1  delivered  no       on_epic:limits  "
                                        <> prUrl
                                        <> "  "
                                        <> Text.take 7 head'
                                        <> "  "
                                        <> c1
                                   , "  t2  planned    no       on_task:t1      -                              -        -          after t1"
                                   ]
