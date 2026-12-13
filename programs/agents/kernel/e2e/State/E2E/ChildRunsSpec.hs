-- | The e2e scenarios of #360 on the built @state@ binary: a re-plan with children at work, a tree of runs, and a child run's own worktree.
module State.E2E.ChildRunsSpec (spec) where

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
        {- The reviewer's probes p2, p3 and p10: a 10x re-plans with its
        children at work, and starts a next round. -}
        describe "a re-plan with children at work" $ do
            it
                "takes a live child's hand-back, a merge and a held wake off the fan-out, then keeps the old breakdown as history"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    let pr n = "https://github.com/o/r/pull/" <> show (n :: Int)
                    for_
                        [["record", "task", "t1", "merged", pr 1], ["record", "spawning", "t2"]]
                        (succeeded <=< state bin repo)
                    w2 <- worktree repo "w2"
                    c2 <- childRun bin w2 parent "n2" "t2"
                    _ <-
                        succeeded
                            =<< state bin repo ["override", "plan", "the", "user", "reshaped", "it"]
                    relay bin repo ["HANDBACK READY " <> Text.pack (pr 2), "Run: " <> c2]
                    for_
                        [ ["record", "task", "t2", "merged", pr 2]
                        , ["record", "held", "t2", pr 3]
                        , ["override", "breakdown", "a", "next", "round"]
                        , taskAdd (plainTask "t3" [])
                        , ["record", "breakdown.done"]
                        ]
                        (succeeded <=< state bin repo)
                    spawns <- succeeded =<< state bin repo ["next"]
                    shown <- succeeded =<< state bin repo ["show"]
                    resumed <- succeeded =<< state bin repo ["resume"]
                    workers <- eventsOf ["worker_handed_back"] repo parent
                    -- The old breakdown's merged tasks are history: only the new one's task is sent.
                    ( take 1 spawns
                        , filter (\line -> any (`Text.isInfixOf` line) ["task t", "replaced:"]) shown
                        , [ Text.unwords (take 2 (Text.words line))
                          | line <- resumed
                          , any (`Text.isPrefixOf` Text.strip line) ["tasks (", "t1 ", "t2 ", "t3 "]
                          ]
                        , length workers
                        )
                        `shouldBe` ( ["SPAWN engineer --task t3 background: yes"]
                                   ,
                                       [ "task t3: not started, tries 0"
                                       , "breakdown 4, replaced:"
                                       , "  task t1: not started, PR merged " <> Text.pack (pr 1) <> ", tries 0"
                                       , "  task t2: child "
                                            <> c2
                                            <> " finished: "
                                            <> Text.pack (pr 2)
                                            <> ", PR merged "
                                            <> Text.pack (pr 2)
                                            <> ", tries 1, held "
                                            <> Text.pack (pr 3)
                                       ]
                                   ,
                                       [ "tasks (breakdown"
                                       , "t1 merged"
                                       , "t2 merged"
                                       , "tasks (breakdown"
                                       , "t3 planned"
                                       ]
                                   , 0
                                   )

            it
                "takes a child's question and another's stop while the 10x re-plans, and a new spawn there"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    _ <- succeeded =<< state bin repo ["record", "spawning", "t1"]
                    w1 <- worktree repo "w1"
                    c1 <- childRun bin w1 parent "n1" "t1"
                    _ <- succeeded =<< state bin repo ["record", "spawning", "t2"]
                    w2 <- worktree repo "w2"
                    _ <- childRun bin w2 parent "n2" "t2"
                    _ <- succeeded =<< state bin repo ["override", "plan", "reshaping"]
                    q1 <- askedQid bin w1 "Design" ["A", "or", "B?"]
                    _ <- succeeded =<< state bin w2 ["stop", "failed", "broke"]
                    _ <-
                        succeeded
                            =<< state
                                bin
                                repo
                                ["rule", Text.unpack q1, "--answer", "A", "--why", "simpler", "--cost", "none"]
                    _ <- succeeded =<< state bin repo ["retry", "t2", "--why", "a fresh agent"]
                    w3 <- worktree repo "w3"
                    c3 <- childRun bin w3 parent "n3" "t2"
                    child <- succeeded =<< state bin w1 ["show"]
                    shown <- succeeded =<< state bin repo ["show"]
                    ( mentions (q1 <> " Design: A or B? - A") child
                        , filter ("task t" `Text.isInfixOf`) shown
                        )
                        `shouldBe` ( True
                                   ,
                                       [ "task t1: child " <> c1 <> " waits to resume, tries 1"
                                       , "task t2: child " <> c3 <> " running, tries 2"
                                       ]
                                   )

            it
                "refuses a relayed hand-back at the breakdown as the child's, takes it back at the engineers, then breaks down anew"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    _ <- succeeded =<< state bin repo ["record", "spawning", "t1"]
                    w1 <- worktree repo "w1"
                    c1 <- childRun bin w1 parent "n1" "t1"
                    _ <- succeeded =<< state bin repo ["override", "breakdown", "re-plan"]
                    let failed = Text.unpack (Text.unlines ["FAILED it died", "Run: " <> c1])
                    refused <- stateIn bin repo failed ["handback", "engineer"]
                    refused.err
                        `shouldBe` [ "state handback: breakdown.handed_back - the run is at breakdown: a child's spawn and hand-back are taken at engineers or off the fan-out"
                                   , "fix: state override engineers \"<why>\"  # then run the child's command again"
                                   ]
                    followed
                        bin
                        (Text.unwords (drop 1 (concatMap Text.words (drop 1 refused.err))))
                        repo
                        ["override", "engineers", "back", "to", "the", "fan-out"]
                    _ <- succeeded =<< stateIn bin repo failed ["handback", "engineer"]
                    for_
                        [ ["override", "breakdown", "re-plan"]
                        , taskAdd (plainTask "t3" [])
                        , ["record", "breakdown.done"]
                        ]
                        (succeeded <=< state bin repo)
                    workers <- eventsOf ["worker_handed_back"] repo parent
                    length workers `shouldBe` 0

            -- The reviewer's probe p6: a stack reordered in place.
            it
                "restacks a task onto a later one once its deps change, a cycle refused with no write"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    let onT2 = ["task", "change", "t1", "--base", "on_task:t2"]
                    -- t2 depends on t1: t1 on t2's branch would build on itself.
                    _ <- fixOf bin repo onT2
                    refusedOnce <- eventsOf ["task_changed"] repo parent
                    for_
                        [ ["task", "change", "t2", "--base", "on_default", "--after", "none"]
                        , onT2 <> ["--after", "t2,t2"]
                        ]
                        (succeeded <=< state bin repo)
                    changed <- eventsOf ["task_changed"] repo parent
                    spawns <- succeeded =<< state bin repo ["next"]
                    resumed <- succeeded =<< state bin repo ["resume"]
                    ( length refusedOnce
                        , length changed
                        , take 1 spawns
                        , [ Text.words line
                          | line <- resumed
                          , any (`Text.isPrefixOf` Text.strip line) ["t1 ", "t2 "]
                          ]
                        )
                        `shouldBe` ( 0
                                   , 2
                                   , ["SPAWN engineer --task t2 background: yes"]
                                   ,
                                       [ ["t1", "planned", "no", "on_task:t2", "-", "-", "-", "after", "t2"]
                                       , ["t2", "planned", "no", "on_default", "-", "-", "-"]
                                       ]
                                   )

        describe "a tree of runs: a 10x under a 10x, an engineer under that" $ do
            it "climbs a question to the top and writes its one answer down to every run" $ \repo -> do
                Tree {mid, midRun, grand, grandRun} <- treeOfRuns bin repo
                qid <- askedQid bin grand "Design" ["which", "store?"]
                let q = Text.unpack qid
                midAsked <- succeeded =<< state bin mid ["next"]
                _ <- succeeded =<< state bin mid ["forward", q]
                topAsked <- succeeded =<< state bin repo ["next"]
                _ <-
                    succeeded
                        =<< state
                            bin
                            repo
                            ["rule", q, "--answer", "postgres", "--why", "already used", "--cost", "none"]
                topResume <- succeeded =<< state bin repo ["next"]
                midResume <- succeeded =<< state bin mid ["next"]
                shown <-
                    traverse (succeeded <=< \run -> state bin run ["show"]) [repo, mid, grand]
                -- The grandchild's own answer, the same, is taken and changes nothing.
                _ <-
                    succeeded
                        =<< state bin grand ["answer", q, "postgres", "--by", Text.unpack midRun]
                again <- succeeded =<< state bin grand ["show"]
                qid `shouldSatisfy` ((grandRun <> ":") `Text.isPrefixOf`)
                take 1 midAsked `shouldSatisfy` mentions ("state forward " <> qid)
                take 1 topAsked `shouldSatisfy` mentions ("state rule " <> qid)
                take 1 topResume
                    `shouldBe` [ "RESUME "
                                    <> midRun
                                    <> " with the answer to "
                                    <> qid
                                    <> ": postgres"
                                    <> resumeTail midRun
                               ]
                take 1 midResume
                    `shouldBe` [ "RESUME "
                                    <> grandRun
                                    <> " with the answer to "
                                    <> qid
                                    <> ": postgres"
                                    <> resumeTail grandRun
                               ]
                map (mentions (qid <> " Design")) shown `shouldBe` [True, True, True]
                map (mentions "postgres") shown `shouldBe` [True, True, True]
                Just again `shouldBe` lastMaybe shown

            it
                "starts the 10x child by a --flow 10x line, spawns in the foreground below the top, and climbs a grandchild's AWAIT ci to it"
                $ \repo -> do
                    Tree {mid, midSpawn, grand, grandFirst} <- treeOfRuns bin repo
                    brief <- succeeded =<< state bin repo ["brief", "10x", "--task", "t1"]
                    writeFile repo.prJson (pullRequest True "OPEN")
                    _ <-
                        succeeded
                            =<< state bin grand ["override", "simplify_plan", "the", "test", "starts", "here"]
                    grandSpawn <- succeeded =<< state bin grand ["next"]
                    _ <-
                        succeeded
                            =<< state bin grand ["override", "await_ci", "the", "test", "starts", "here"]
                    grandAwait <- succeeded =<< state bin grand ["next"]
                    midAwait <- succeeded =<< state bin mid ["next"]
                    topAwait <- succeeded =<< state bin repo ["next"]
                    lastMaybe brief `shouldSatisfy` any (" --flow 10x " `Text.isInfixOf`)
                    -- The task's Fuel is the grandchild's from init: it gathers at once, its researchers in the foreground.
                    take 1 grandFirst `shouldBe` ["RUN one option below"]
                    grandFirst
                        `shouldSatisfy` mentions "which spawns a researcher in the foreground"
                    map (take 1) [midSpawn, grandSpawn]
                        `shouldBe` [ ["SPAWN engineer --task g1 background: no"]
                                   , ["SPAWN simplify-plan background: no"]
                                   ]
                    map (take 1) [grandAwait, midAwait]
                        `shouldBe` replicate 2 ["HANDBACK AWAIT ci " <> prUrl]
                    take 1 topAwait
                        `shouldBe` [ciAwaited]

        describe "a child run's own worktree" $ do
            -- Pinned, so a fork the derivation stops finding fails here and is not silently untried.
            it "is tried at every fork whose children start a run of their own" $ \_ ->
                [ (flow, stateNameText (placeName place), roleText role, child)
                | (flow, place, role, child) <- childRunForks
                ]
                    `shouldBe` [ (EngineerFlow, "spawn_review", "review-lead", ReviewFlow)
                               , (TenXFlow, "spawn_engineers", "engineer", EngineerFlow)
                               , (ArchitectFlow, "review/review_code", "review-lead", ReviewFlow)
                               , (ArchitectFlow, "spawn_delegates", "engineer", EngineerFlow)
                               ]
            for_ childRunForks $ \(flow, place, role, child) ->
                it
                    ( "is made where a "
                        <> Text.unpack (flowText flow)
                        <> " run's "
                        <> Text.unpack (stateNameText (placeName place))
                        <> " brief starts a "
                        <> Text.unpack (flowText child)
                        <> " child, resumed there, and removed once it stops"
                    )
                    $ \repo -> do
                        let (reach, task) = reachingFork (graphOf flow) place
                        _ <-
                            startedIn
                                bin
                                repo
                                ["--notes", repo.notes, "--flow", Text.unpack (flowText flow)]
                        for_ reach (succeeded <=< state bin repo . map Text.unpack)
                        (run, own) <-
                            briefedChild
                                bin
                                repo
                                ( map
                                    Text.unpack
                                    (["brief", roleText role] <> task)
                                )
                                (initLineRunsIn child repo)
                                (repo.root </> "child")
                        home <- canonicalizePath (repo.root </> ".local" </> "state")
                        own.work `shouldBe` home </> "state" </> "worktrees" </> Text.unpack run
                        parentHead <- gitOut repo ["rev-parse", "HEAD"]
                        gitOut own ["rev-parse", "HEAD"] `shouldReturn` parentHead
                        resumed <- succeeded =<< state bin repo ["init", "--resume", Text.unpack run]
                        resumed `shouldContain` [nextIn own.work]
                        _ <- succeeded =<< state bin own ["stop", "failed", "the", "test", "ends", "it"]
                        doesDirectoryExist own.work `shouldReturn` False

            it
                "starts an architect's review-lead's review run by its brief from any directory, judging the architect's requirements in a worktree of its own, gone at its end"
                $ \repo -> do
                    _ <- startedIn bin repo ["--notes", repo.notes, "--flow", "architect"]
                    for_
                        [ ["record", "fuel.set", "low"]
                        , ["record", "architect.review"]
                        , ["requirement", "add", "--source", "decision", "A concern of the talk"]
                        ]
                        (succeeded <=< state bin repo)
                    (run, lead) <-
                        briefedChild
                            bin
                            repo
                            ["brief", "review-lead"]
                            repo {work = repo.root}
                            (repo.root </> "review-notes")
                    done <- reviewedIn bin lead ["R1"] 0 ["--verdict", "R1=met"]
                    take 2 done `shouldBe` ["HANDBACK READY R1=met findings: none", "Run: " <> run]
                    doesDirectoryExist lead.work `shouldReturn` False

            it
                "chains a 10x task's engineer and its review-lead's review run, each started by its brief from the 10x's directory"
                $ \repo -> do
                    _ <- startedIn bin repo ["--notes", repo.notes, "--flow", "10x"]
                    w1 <- worktree repo "w1"
                    _ <- brokenDown bin repo [(plainTask "t1" []) {worktree = shellPath w1.work}]
                    let engineer = w1 {notes = repo.root </> "n1"}
                    engineerRun <-
                        briefedInit bin repo ["brief", "engineer", "--task", "t1"] repo engineer.notes
                            >>= \case
                                [line, _, "next: state next"]
                                    | Just run <- Text.stripPrefix "started " line -> pure run
                                other -> fail ("not started in its task's worktree: " <> show other)
                    _ <- driveOn bin engineer [Override "spawn_review", Commit]
                    (run, lead) <-
                        briefedChild
                            bin
                            engineer
                            ["brief", "review-lead"]
                            repo
                            (repo.root </> "review-notes")
                    done <- reviewedIn bin lead [] 0 []
                    shown <- succeeded =<< state bin engineer ["show"]
                    take 2 done `shouldBe` ["HANDBACK READY findings: none", "Run: " <> run]
                    doesDirectoryExist lead.work `shouldReturn` False
                    take 1 shown `shouldBe` ["run: " <> engineerRun <> " (engineer)"]
                    shown `shouldContain` ["step: pick"]

            it
                "briefs an engineer's review run's first group to check for unasked scope, its requirements headed by the engineer's plan"
                $ \repo -> do
                    _ <- drive bin repo (Record ["fuel.set", "balanced"] : toImplement)
                    _ <-
                        succeeded
                            =<< state bin repo ["requirement", "add", "--source", "plan", "The change holds"]
                    engineer <- runOf bin repo
                    -- Of the diff from main: a PR's gather asks GitHub for its threads, which the fake gh lacks.
                    lead <-
                        state
                            bin
                            repo
                            [ "init"
                            , "--notes"
                            , repo.root </> "review-notes"
                            , "--parent"
                            , Text.unpack engineer
                            , "--flow"
                            , "review"
                            , "--base"
                            , "main"
                            ]
                            >>= succeeded
                            >>= \case
                                [_, _, next]
                                    | Just top <- ownWorktreeNamed next ->
                                        pure repo {work = Text.unpack top, notes = repo.root </> "review-notes"}
                                other -> fail ("not started in a worktree of its own: " <> show other)
                    for_
                        [ ["record", "fuel.set", "low"]
                        , ["next"]
                        , ["record", "review_plan.done", "code", "R1"]
                        ]
                        (succeeded <=< state bin lead)
                    brief <- succeeded =<< state bin lead ["brief", "reviewer", "--reviewer", "G1"]
                    listed <- succeeded =<< state bin lead ["requirements"]

                    filter ("Unasked scope: " `Text.isPrefixOf`) brief
                        `shouldSatisfy` ((== 1) . length)
                    take 1 listed `shouldBe` ["plan: " <> Text.pack (repo.notes </> "plan.md")]
                    listed `shouldContain` ["- R1 (v1): The change holds"]

            it
                "runs a user's review where it starts and keeps that worktree"
                $ \repo -> do
                    _ <-
                        startedIn bin repo ["--notes", repo.notes, "--flow", "review", "--base", "main"]
                    done <- strictlyReviewed bin repo
                    take 1 done `shouldBe` ["DONE R1=met findings: none"]
                    doesDirectoryExist repo.work `shouldReturn` True

            it
                "cuts a risk too long for review_plan's advice and names the state sql that prints it whole"
                $ \repo -> do
                    let facts = Text.replicate 2000 "the facts "
                    _ <-
                        startedIn bin repo ["--notes", repo.notes, "--flow", "review", "--base", "main"]
                    advice <- strictlyAtPlan bin repo ("READY\n" <> facts <> "\n")
                    let cut = filter (Text.isInfixOf " cut to fit, whole in: ") advice
                    rows <-
                        traverse
                            (\sql -> drop 1 <$> (succeeded =<< state bin repo ["sql", Text.unpack sql]))
                            (mapMaybe sqlLoaded cut)
                    ( map (Text.takeWhile (/= ' ')) cut
                        , [Text.takeWhile (/= '\t') row | row <- concat rows, facts `Text.isInfixOf` row]
                        )
                        `shouldBe` (["risk,"], ["risk"])

            it "syncs the PR a review names on a detached HEAD" $ \repo -> do
                git repo ["checkout", "-q", "--detach"]
                _ <-
                    startedIn
                        bin
                        repo
                        ["--notes", repo.notes, "--flow", "review", "--pr", roundUrlString]
                advice <- succeeded =<< state bin repo ["next"]
                filter (Text.isPrefixOf "  PR") advice
                    `shouldBe` ["  PR: " <> Text.pack roundUrlString <> " (ready)"]
