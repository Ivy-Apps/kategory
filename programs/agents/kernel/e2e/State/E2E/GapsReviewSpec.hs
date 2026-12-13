-- | The e2e scenarios of #360 on the built @state@ binary: gaps, needs and stopgaps, the review loop, tiers, audit, slices, requirements and briefs.
module State.E2E.GapsReviewSpec (spec) where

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
            "logs a gap per Gap: line of a hand-back, telling a malformed one the allowed words, then shows them and resumes the open blocker, counting the rest"
            $ \repo -> do
                _ <-
                    drive
                        bin
                        repo
                        [ Record ["fuel.set", "balanced"]
                        , Record ["gather.research"]
                        , Spawn "researcher"
                        ]
                back <-
                    succeeded
                        =<< hook
                            hookBin
                            repo
                            "handback"
                            ( reportedBack
                                repo
                                "researcher"
                                ( researched
                                    <> "Gap: setup tool papercut slow grep\nGap: kernel blocker the fold drops a line\nGap: odd words\n"
                                )
                            )
                shown <- Text.unlines <$> (succeeded =<< state bin repo ["show"])
                resumed <- succeeded =<< state bin repo ["resume"]
                ( any ("gap -> " `Text.isInfixOf`) back
                    , any
                        ( Text.isInfixOf
                            ( "gap logged as harness other slowdown, its words not Gap: <source> <kind> <severity> <text>, "
                                <> "source harness|code|setup, kind kernel|prose|tool|permission|ci|process|other, severity blocker|slowdown|papercut"
                            )
                        )
                        back
                    , all
                        (`Text.isInfixOf` shown)
                        [ "setup tool papercut \"slow grep\""
                        , "harness kernel blocker \"the fold drops a line\""
                        , "by researcher"
                        ]
                    , drop
                        1
                        (dropWhile (not . ("open gaps (3, 1 blocker):" `Text.isPrefixOf`)) resumed)
                    )
                    `shouldSatisfy` \case
                        (True, True, True, blocker : rest : _) ->
                            " kernel blocker \"the fold drops a line\"" `Text.isSuffixOf` blocker
                                && rest == "  ... 2 more, none a blocker: state show"
                        _ -> False
                types <- loggedTypes bin repo
                length (filter (== "gap") types) `shouldBe` 3

        it
            "records an instruction, a need and a stopgap, each printing its row and the next command, then resumes them"
            $ \repo -> do
                _ <- drive bin repo []
                run <- runOf bin repo
                printed <-
                    traverse
                        (succeeded <=< state bin repo)
                        [ ["record", "instructed", "rule", "ask before you push"]
                        , ["record", "user_needed", "add the deploy key", "--url", keysUrl]
                        , ["record", "stopgap", "deploy.region", "\"eu\"", "--reason", "no typed row"]
                        ]
                resumed <- succeeded =<< state bin repo ["resume"]
                ( printed
                    , filter
                        ( \line -> any (`Text.isInfixOf` line) ["ask before", "deploy key", "deploy.region"]
                        )
                        resumed
                    )
                    `shouldBe` (
                                   [ ["recorded 2 instructed -> fuel", "next: state next"]
                                   , ["recorded 3 user_needed -> fuel", "next: state next"]
                                   , ["recorded 4 stopgap_set -> fuel", "next: state next"]
                                   ]
                               ,
                                   [ "  2 rule \"ask before you push\""
                                   , "  - do " <> run <> ":3 \"add the deploy key\" at " <> Text.pack keysUrl
                                   , "  " <> run <> ":4 run deploy.region \"eu\" - no typed row"
                                   ]
                               )

        it "owes the user a need that blocks a task until it is done" $ \repo -> do
            run <- tenXAtFanOut bin repo
            need <- (+ 1) . length <$> loggedTypes bin repo
            let needId = Text.unpack run <> ":" <> show need
                owed = filter ("  - do " `Text.isPrefixOf`)
            _ <-
                succeeded
                    =<< state bin repo ["record", "user_needed", "grant access", "--blocks", "t2"]
            open <- owed <$> (succeeded =<< state bin repo ["resume"])
            _ <- succeeded =<< state bin repo ["record", "user_needed", needId, "--done"]
            done <- owed <$> (succeeded =<< state bin repo ["resume"])
            (open, done)
                `shouldBe` (["  - do " <> Text.pack needId <> " \"grant access\" blocks t2"], [])

        it
            "closes a child's need from the parent's worktree, logging the close in the child only"
            $ \repo -> do
                parent <- tenXAtFanOut bin repo
                w1 <- worktree repo "w1"
                child <- childRun bin w1 parent "n1" "t1"
                need <- (+ 1) . length <$> loggedTypes bin w1
                _ <-
                    succeeded
                        =<< state bin w1 ["record", "user_needed", "grant access"]
                _ <-
                    succeeded
                        =<< state
                            bin
                            repo
                            ["record", "user_needed", Text.unpack child <> ":" <> show need, "--done"]
                let closes run =
                        length . filter ("\"type\":\"user_needed_done\"" `Text.isInfixOf`)
                            <$> dumpOf bin repo run
                closed <- traverse closes [child, parent]
                closed `shouldBe` [1, 0]

        it
            "refuses outside_run_tree the close of an unrelated run's need, writing nothing"
            $ \repo -> do
                mine <- startedRun bin repo
                w1 <- worktree repo "w1"
                other <- startedIn bin w1 ["--notes", repo.root </> "n1"]
                need <- (+ 1) . length <$> loggedTypes bin w1
                _ <- succeeded =<< state bin w1 ["record", "user_needed", "grant access"]
                let needId = other <> ":" <> Text.pack (show need)
                    logs = traverse (dumpOf bin repo) [mine, other]
                before' <- logs
                refused <-
                    state bin repo ["record", "user_needed", Text.unpack needId, "--done"]
                after <- logs
                (refused.code, refused.err, after == before')
                    `shouldBe` ( 2
                               ,
                                   [ "state record: outside_run_tree "
                                        <> needId
                                        <> " - no run of run "
                                        <> mine
                                        <> "'s tree has such a line"
                                   , "fix: state next  # the run has no open need"
                                   ]
                               , True
                               )

        it "resumes a stopgap until it is unset, and dumps both events" $ \repo -> do
            _ <- drive bin repo []
            run <- runOf bin repo
            let stopgapLines = filter ("a.b" `Text.isInfixOf`)
            _ <-
                succeeded
                    =<< state bin repo ["record", "stopgap", "a.b", "\"x\"", "--reason", "r"]
            set <- stopgapLines <$> (succeeded =<< state bin repo ["resume"])
            _ <-
                succeeded
                    =<< state bin repo ["record", "stopgap", "a.b", "--unset", "--reason", "r"]
            unset <- stopgapLines <$> (succeeded =<< state bin repo ["resume"])
            types <- loggedTypes bin repo
            dumped' <- dumpOf bin repo run
            ( set
                , unset
                , drop 1 types
                , length (filter ("\"value\":\"x\"" `Text.isInfixOf`) dumped')
                )
                `shouldBe` ( ["  " <> run <> ":2 run a.b \"x\" - r"]
                           , []
                           , ["stopgap_set", "stopgap_unset"]
                           , 1
                           )

        it "writes nothing for a stopgap with no reason or one a guardrail refuses" $ \repo -> do
            _ <- drive bin repo []
            before' <- loggedTypes bin repo
            codes <-
                traverse
                    (fmap (.code) . state bin repo . ("record" :) . ("stopgap" :))
                    [ ["a.b", "\"x\""]
                    , ["Bad.Key", "1", "--reason", "key grammar"]
                    , ["a.b", "{\"k\":1,\"k\":2}", "--reason", "repeated key"]
                    , ["a.b", "9007199254740992", "--reason", "big integer"]
                    , ["a.b", "\"\\ud800\"", "--reason", "lone surrogate"]
                    , ["a.b", "\"" <> replicate 1100 'x' <> "\"", "--reason", "too big"]
                    , ["a.b", "null", "--reason", "top-level null"]
                    ]
            after' <- loggedTypes bin repo
            (filter (== 0) codes, after') `shouldBe` ([], before')

        it "lists the verbs it always did" $ \repo -> do
            help <- succeeded =<< state bin repo ["--help"]
            pure (golden "usage/state.txt" (Text.unlines help))

        it "fixes a gap in a run that stopped, and refuses a closed gap gap_closed" $ \repo -> do
            _ <- drive bin repo []
            _ <-
                succeeded =<< state bin repo ["record", "gap", "--source", "harness", "a gap"]
            _ <- succeeded =<< state bin repo ["stop", "failed", "no", "access"]
            run <- runOf bin repo
            let gap = Text.unpack run <> ":2"
            _ <-
                succeeded
                    =<< state bin repo ["gap", "fixed", gap, "--pr", "https://github.com/o/r/pull/3"]
            again <- state bin repo ["gap", "wontfix", gap, "out", "of", "scope"]
            rows <- dumpOf bin repo run
            ( again.code
                , [ Text.takeWhile (/= ',') (snd (Text.breakOn "\"type\":" row))
                  | row <- drop 3 rows
                  ]
                , any ("\"code\":\"gap_closed\"" `Text.isInfixOf`) rows
                )
                `shouldBe` (2, ["\"type\":\"gap_fixed\"", "\"type\":\"refused\""], True)

        it
            "fixes a gap of another run from this worktree, logging the move in that run only"
            $ \repo -> do
                _ <- drive bin repo []
                _ <-
                    succeeded =<< state bin repo ["record", "gap", "--source", "harness", "a gap"]
                filer <- runOf bin repo
                w1 <- worktree repo "w1"
                mover <- startedIn bin w1 ["--notes", repo.root </> "w1-notes"]
                _ <-
                    succeeded
                        =<< state
                            bin
                            w1
                            [ "gap"
                            , "fixed"
                            , Text.unpack filer <> ":2"
                            , "--pr"
                            , "https://github.com/o/r/pull/3"
                            ]
                let fixes run =
                        length . filter ("\"type\":\"gap_fixed\"" `Text.isInfixOf`)
                            <$> dumpOf bin repo run
                moves <- traverse fixes [filer, mover]
                (filer /= mover, moves) `shouldBe` (True, [1, 0])

        it "tells a gap move naming a run the store lacks unknown_gap, logging nothing" $ \repo -> do
            _ <- drive bin repo []
            before <- logLines bin repo
            refused <-
                state
                    bin
                    repo
                    ["gap", "fixed", "nope:1", "--pr", "https://github.com/o/r/pull/3"]
            after <- logLines bin repo
            ( refused.code
                , any (": unknown_gap nope:1 - " `Text.isInfixOf`) refused.err
                , after - before
                )
                `shouldBe` (2, True, 0)

        it "refuses a gap whose evidence names no stored line unknown_event" $ \repo -> do
            _ <- drive bin repo []
            refused <-
                state
                    bin
                    repo
                    ["record", "gap", "--source", "harness", "--evidence", "nope:9", "a", "gap"]
            rows <- dumped bin repo
            (refused.code, any ("\"code\":\"unknown_event\"" `Text.isInfixOf`) rows)
                `shouldBe` (2, True)

        describe "the review loop" $ do
            it "asks Stuck when rounds 1 and 2 pick the same row" $ \repo -> do
                _ <-
                    drive
                        bin
                        repo
                        ( atReview
                            <> childRound
                            <> fixed "f1"
                            <> reviewRound "f2" "1.blockers.1" []
                        )
                advice <- succeeded =<< state bin repo ["next"]
                take 1 advice
                    `shouldBe` [ "ASK Stuck the fix loop repeats row 1.blockers.1: go on, change course, or stop?"
                               ]

            it
                "offers a stuck loop's exit at fixers once Stuck was asked, dropping the live fix slice first, and takes it to describe with no override"
                $ \repo -> do
                    _ <-
                        drive
                            bin
                            repo
                            ( atReview
                                <> childRound
                                <> fixed "f1"
                                <> reviewRound "f2" "1.blockers.1" []
                                <> [AskUser "Stuck" ["stop?"]]
                            )
                    advice <- succeeded =<< state bin repo ["next"]
                    filter ("pick.final" `Text.isInfixOf`) advice
                        `shouldBe` [ "    state slice drop f2 && state record pick.final [--row <label>]... [--verdict R<number>=<met|not-met|unverified>]... - on to describe"
                                   ]
                    exited <-
                        driveOn
                            bin
                            repo
                            [Slicing ["drop", "f2"], Record ["pick.final", "--row", "1.blockers.1"]]
                    exited `shouldBe` ["slice_dropped -> fix", "pick.final -> describe"]

            it
                "refuses two fix slices for two picked rows, then fixes three rows by two parallel fixers, merged and joined, to a --fixes re-review"
                $ \repo -> do
                    _ <-
                        drive
                            bin
                            repo
                            ( atReview
                                <> [ Commit
                                   , ChildReview [] 3 []
                                   , fixSlice "f1" ["--row", "1.blockers.1"]
                                   , fixSlice "f2" ["--row", "1.blockers.2"]
                                   ]
                            )
                    refused <-
                        state
                            bin
                            repo
                            ["record", "pick.loop", "--row", "1.blockers.1", "--row", "1.blockers.2"]
                    picked <-
                        driveOn
                            bin
                            repo
                            [ Slicing ["change", "f2", "--row", "1.blockers.2", "--row", "1.blockers.3"]
                            , Record ["pick.loop"]
                            ]
                    sent <- succeeded =<< state bin repo ["next"]
                    joined <-
                        driveOn
                            bin
                            repo
                            [ Slicing ["spawned", "f1"]
                            , Slicing ["spawned", "f2"]
                            , Commit
                            , FixerHandback "f1" (const "READY\nDone.\nTouches: interface\n")
                            , Commit
                            , FixerHandback "f2" ready
                            , Merged "f1"
                            , Merged "f2"
                            , FixJoined
                            ]
                    advice <- succeeded =<< state bin repo ["next"]

                    (refused.code, refused.err)
                        `shouldBe` ( 2
                                   ,
                                       [ "state record: pick.loop - 2 fix slices for row 1.blockers.1, row 1.blockers.2: 2 problems or fewer take one, as a fixer's start costs more than the split saves"
                                       , "fix: state slice change f1 --row 1.blockers.1 --row 1.blockers.2 && state slice drop f2  # so one fix slice holds them all"
                                       ]
                                   )
                    picked `shouldBe` ["slice_changed -> pick", "pick.loop -> fixers"]
                    filter ("SPAWN " `Text.isPrefixOf`) sent
                        `shouldBe` [ "SPAWN fixer --slice f1 background: yes"
                                   , "SPAWN fixer --slice f2 background: yes"
                                   ]
                    joined
                        `shouldBe` [ "slice_spawned -> fixers"
                                   , "slice_spawned -> fixers"
                                   , "slice_handed_back -> fixers"
                                   , "slice_handed_back -> fixers"
                                   , "slice_merged -> fixers"
                                   , "slice_merged -> fix"
                                   , "fix.done -> re_review"
                                   ]
                    (take 1 advice, filter ("  fixers touched: " `Text.isPrefixOf`) advice)
                        `shouldBe` ( ["SPAWN review-lead background: yes"]
                                   , ["  fixers touched: interface - a --fixes review"]
                                   )

            it "refuses a pick.loop past Balanced's 6 re-reviews, then exits by pick.final" $ \repo -> do
                let rounds =
                        concat
                            [ pass <> fixed slice
                            | (slice, pass) <-
                                ("f1", childRound)
                                    : [ ("f" <> show n, reviewRound ("f" <> show n) ("R" <> show n) [])
                                      | n <- [2 .. 6 :: Int]
                                      ]
                            ]
                _ <- drive bin repo (atReview <> rounds <> [Handback "review-lead" reviewed])
                advice <- succeeded =<< state bin repo ["next"]
                (take 1 advice, filter ("  Re-reviews: " `Text.isPrefixOf`) advice)
                    `shouldBe` (
                                   [ "RUN state record pick.final [--row <label>]... [--verdict R<number>=<met|not-met|unverified>]..."
                                   ]
                               , ["  Re-reviews: 6 of 6 used, none left"]
                               )
                refused <- state bin repo ["record", "pick.loop", "--row", "R7"]
                (refused.code, refused.err)
                    `shouldBe` ( 2
                               ,
                                   [ "state record: the spend at pick - Re-reviews allows 6 at this Fuel, all spent"
                                   , "fix: state record pick.final  # with --row, --verdict as it needs"
                                   ]
                               )
                exited <- succeeded =<< state bin repo ["record", "pick.final"]
                recorded exited `shouldBe` ["pick.final -> describe"]

        describe "tiers on notes and artifacts" $ do
            it
                "refuses a note with no tier and logs nothing; each fix logs it at its tier, a retier moves one, as state sql shows"
                $ \repo -> do
                    run <- goalRun bin repo
                    before <- dumpOf bin repo run
                    refused <- state bin repo ["note", "--topic", "traps", "it's \"cold\""]
                    unlogged <- dumpOf bin repo run
                    let fixes = mapMaybe (Text.stripPrefix "fix: ") refused.err
                        first = Text.pack (show (length before + 1))
                        tiers =
                            succeeded
                                =<< state
                                    bin
                                    repo
                                    ["sql", "select tier from notes where text = 'it''s \"cold\"' order by id"]
                    for_ fixes (succeeded <=< shellLine bin repo)
                    logged <- tiers
                    _ <-
                        succeeded =<< state bin repo ["retier", Text.unpack first, "--tier", "archive"]
                    moved <- tiers
                    (refused.code, unlogged == before, logged, moved)
                        `shouldBe` ( 2
                                   , True
                                   , ["tier", "core", "useful", "archive"]
                                   , ["tier", "archive", "useful", "archive"]
                                   )

            it
                "logs a plan.done's plan as core, and a handover's re-snapshot of it at its tier, with no --tier"
                $ \repo -> do
                    _ <- goalRun bin repo
                    _ <- driveOn bin repo (Record ["fuel.set", "balanced"] : throughDerisk)
                    plan <- writtenPlan repo
                    _ <- succeeded =<< state bin repo ["record", "plan.done", plan]
                    writeFile plan "a newer plan"
                    _ <-
                        succeeded
                            =<< state
                                bin
                                repo
                                contextHandover
                    tiers <-
                        succeeded
                            =<< state bin repo ["sql", "select kind, tier from artifacts order by id"]
                    tiers `shouldBe` ["kind\ttier", "plan\tcore", "plan\tcore"]

        describe "audit" $ do
            it "puts every ruling of a child run in show and in its hand-back" $ \repo -> do
                parent <- tenXAtFanOut bin repo
                w1 <- worktree repo "w1"
                child <- childRun bin w1 parent "child" "t1"
                qid <- askedQid bin w1 "Pick" ["which", "lib?"]
                let ruling = "Ruling " <> qid <> " Pick: zod - already used - none"
                _ <-
                    succeeded
                        =<< state
                            bin
                            w1
                            [ "rule"
                            , Text.unpack qid
                            , "--answer"
                            , "zod"
                            , "--why"
                            , "already used"
                            , "--cost"
                            , "none"
                            ]
                shown <- succeeded =<< state bin w1 ["show"]
                shown `shouldContain` ["rulings:", "  " <> ruling]
                forwarded <-
                    succeeded =<< state bin w1 ["ask", "--kind", "Design", "which", "store?"]
                forwarded `shouldContain` [ruling]
                stopped <- succeeded =<< state bin w1 ["stop", "failed", "no", "access"]
                stopped
                    `shouldBe` ["stopped", "HANDBACK FAILED no access", "Run: " <> child, ruling]

            it
                "lists a child's IMPORTANT ruling first, and merges its task like any other"
                $ \repo -> do
                    parent <- tenXAtFanOut bin repo
                    _ <- succeeded =<< state bin repo ["record", "spawning", "t1"]
                    w1 <- worktree repo "w1"
                    child <- childRun bin w1 parent "child" "t1"
                    routine <- askedQid bin w1 "Pick" ["which", "lib?"]
                    important <- askedQid bin w1 "Pick" ["which", "store?"]
                    for_
                        [
                            [ "rule"
                            , Text.unpack routine
                            , "--answer"
                            , "zod"
                            , "--why"
                            , "already used"
                            , "--cost"
                            , "none"
                            ]
                        ,
                            [ "rule"
                            , Text.unpack important
                            , "--important"
                            , "--answer"
                            , "sqlite"
                            , "--why"
                            , "one file"
                            , "--cost"
                            , "a migration"
                            ]
                        ]
                        (succeeded <=< state bin w1)
                    shown <- succeeded =<< state bin w1 ["show"]
                    let rulings = takeWhile ("  " `Text.isPrefixOf`) (drop 1 (dropWhile (/= "rulings:") shown))
                    _ <-
                        succeeded
                            =<< stateIn
                                bin
                                repo
                                ( Text.unpack
                                    (Text.unlines (["READY " <> prUrl, "Run: " <> child] <> map Text.strip rulings))
                                )
                                ["handback", "engineer"]
                    _ <-
                        succeeded =<< state bin repo ["record", "task", "t1", "merged", prUrlString]
                    rulings
                        `shouldBe` [ "  Ruling IMPORTANT " <> important <> " Pick: sqlite - one file - a migration"
                                   , "  Ruling " <> routine <> " Pick: zod - already used - none"
                                   ]

        describe "an engineer's slices" $ do
            it
                "plans slices at any step, logs a spawn recorded twice once, and refuses a cycle with a fix"
                $ \repo -> do
                    _ <- startedRun bin repo
                    for_
                        [ ["slice", "add", "s1", "Build", "the", "parser"]
                        , ["slice", "add", "s2", "--after", "s1", "Wire", "it", "in"]
                        , ["slice", "spawned", "s1"]
                        ]
                        (succeeded <=< state bin repo)
                    again <- succeeded =<< state bin repo ["slice", "spawned", "s1"]
                    fix <- fixOf bin repo ["slice", "change", "s1", "--after", "s2"]
                    followed bin fix repo ["slice", "change", "s1", "--after", "none"]
                    _ <- succeeded =<< state bin repo ["slice", "merged", "s1", replicate 40 'a']
                    types <- loggedTypes bin repo
                    (again, fix, filter ("slice_" `Text.isPrefixOf`) types)
                        `shouldBe` ( ["slice s1 spawned v1 already: nothing written", "next: state next"]
                                   , "state slice change s1 --after none  # so it waits on no slice of the cycle"
                                   , ["slice_added", "slice_added", "slice_spawned", "slice_changed", "slice_merged"]
                                   )

            it "refuses to drop a running slice until its stop is recorded" $ \repo -> do
                _ <- startedRun bin repo
                for_
                    [["slice", "add", "s1", "Build", "it"], ["slice", "spawned", "s1"]]
                    (succeeded <=< state bin repo)
                fix <- fixOf bin repo ["slice", "drop", "s1"]
                fix
                    `shouldBe` "state slice stopped s1 && state slice drop s1  # once its worker is stopped"
                followed bin fix repo ["slice", "stopped", "s1"]
                followed bin fix repo ["slice", "drop", "s1"]

        describe "a run's requirements" $
            it "stores each edit at schema version 1 and prints the live ones by id" $ \repo -> do
                _ <- startedRun bin repo
                for_
                    [ ["requirement", "add", "--source", "plan", "One"]
                    , ["requirement", "add", "--source", "security", "Two"]
                    , ["requirement", "change", "R1", "One", "again"]
                    , ["requirement", "drop", "R2"]
                    , ["requirement", "add", "--source", "decision", "Three"]
                    ]
                    (succeeded <=< state bin repo)
                file <- succeeded =<< state bin repo ["requirements"]
                rows <- dumped bin repo
                ( file
                    , [ (kind, column "schema_version" row)
                      | row <- rows
                      , Just (String kind) <- [column "type" row]
                      , "requirement_" `Text.isPrefixOf` kind
                      ]
                    )
                    `shouldBe` ( ["- R1 (v2): One again", "- R3 (v1): Three"]
                               , map
                                    (,Just (Number 1))
                                    [ "requirement_added"
                                    , "requirement_added"
                                    , "requirement_changed"
                                    , "requirement_dropped"
                                    , "requirement_added"
                                    ]
                               )

        describe "brief" $ do
            it "gives a refactorer its step's task and the stop rule" $ \repo -> do
                _ <- drive bin repo []
                stopRule <- succeeded =<< state bin repo ["render", "stop-rule"]
                brief <-
                    succeeded =<< state bin repo ["brief", "refactorer", "--section", "refactor"]
                take 1 brief `shouldBe` ["## refactor"]
                brief `shouldSatisfy` (stopRule `isSuffixOf`)

            it
                "gives a fixer only the step the run is at, and a worker no command of the lead's"
                $ \repo -> do
                    _ <- drive bin repo (atReview <> childRound)
                    fixer <- succeeded =<< state bin repo ["brief", "fixer"]
                    filter ("## " `Text.isPrefixOf`) fixer `shouldBe` ["## fix_slice"]
                    for_
                        [ ("researcher", "research")
                        , ("implementer", "implement_slice")
                        , ("refactorer", "refactor")
                        , ("fixer", "fix_slice")
                        ]
                        $ \(role, step) -> do
                            brief <- succeeded =<< state bin repo ["brief", role, "--section", step]
                            brief
                                `shouldSatisfy` (not . any (\line -> any (`Text.isInfixOf` line) ["state record", "state brief"]))

            it "gives a review-lead the plan-wrong line, not the stop rule" $ \repo -> do
                _ <- drive bin repo []
                planWrong <- succeeded =<< state bin repo ["render", "plan-wrong"]
                stopRule <- succeeded =<< state bin repo ["render", "stop-rule"]
                brief <-
                    succeeded
                        =<< state bin repo ["brief", "review-lead", "--section", "review_code"]
                brief `shouldSatisfy` (planWrong `isSuffixOf`)
                brief `shouldSatisfy` (not . any (`elem` stopRule))

            it "prints a reviewer's hand-back block the kernel reads back" $ \repo -> do
                block <- succeeded =<< state bin repo ["render", "review-handback"]
                parseBlock
                    (Set.fromList exampleBlock.coverage)
                    (Map.keysSet exampleBlock.requirements)
                    (Text.unlines block)
                    `shouldBe` (exampleBlock, [])

            it "ends an engineer's brief with the line that starts its run under this one" $ \repo -> do
                run <- tenXAtFanOut bin repo
                brief <- succeeded =<< state bin repo ["brief", "engineer", "--task", "t1"]
                drop 1 (dropWhile (/= "") brief)
                    `shouldBe` ["state init --notes <dir> --parent " <> run <> " --task t1"]

            it
                "gives a run at no fan-out a brief to fill in, ending in the line that starts a child with no task, then its Fuel line"
                $ \repo -> do
                    parent <- startedIn bin repo ["--notes", repo.notes, "--flow", "architect"]
                    brief <- succeeded =<< state bin repo ["brief", "engineer"]
                    ( take 3 brief
                        , filter ("## " `Text.isPrefixOf`) brief
                        , drop (length brief - 2) brief
                        )
                        `shouldBe` ( ["Fuel: <low|balanced|max>", "Base: <branch>", "Branch: <branch>"]
                                   , ["## The user's words", "## Plan", "## Acceptance criteria"]
                                   ,
                                       [ "state init --notes <dir> --parent " <> parent
                                       , "Once init succeeds, record the Fuel line in a new call: state record fuel.set <level>."
                                       ]
                                   )
