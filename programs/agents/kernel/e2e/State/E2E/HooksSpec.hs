-- | The e2e scenarios of #360 on the built @state@ binary: the hooks: what they record and tell.
module State.E2E.HooksSpec (spec) where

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
        describe "the hooks" $ do
            it "are silent in a worktree with no run" $ \repo -> do
                said <- hook hookBin repo "resume" (sessionStart repo)
                (said.code, said.out) `shouldBe` (0, [])

            it "tell a resumed session where its run stands" $ \repo -> do
                _ <- drive bin repo [Record ["fuel.set", "balanced"]]
                said <- succeeded =<< hook hookBin repo "resume" (sessionStart repo)
                said `shouldSatisfy` mentions "step: gather"

            it "record a hand-back seen twice once, appending what they recorded" $ \repo -> do
                _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
                brief <- succeeded =<< state bin repo ["brief", "implementer", "--slice", "s1"]
                _ <-
                    succeeded
                        =<< hook
                            hookBin
                            repo
                            "spawn"
                            (spawnedWith repo "implementer" "i1" (Text.unlines brief))
                _ <-
                    succeeded
                        =<< hook hookBin repo "bind" (spawnResult repo Null "implementer" "i1")
                before <- logLines bin repo
                first <- succeeded =<< hook hookBin repo "handback" (implementerBack repo)
                once <- logLines bin repo
                again <- succeeded =<< hook hookBin repo "handback" (implementerBack repo)
                twice <- logLines bin repo
                first `shouldSatisfy` mentions "state: recorded"
                once `shouldSatisfy` (> before)
                (again, twice) `shouldBe` ([], once)

            it
                "and the lead recording one slice's spawn and hand-back log each once"
                $ \repo -> do
                    -- The lead records s1's spawn as it draws it ('atImplement').
                    _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
                    drove <- length <$> loggedTypes bin repo
                    brief <- succeeded =<< state bin repo ["brief", "implementer", "--slice", "s1"]
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "spawn"
                                (spawnedWith repo "implementer" "i1" (Text.unlines brief))
                    _ <-
                        succeeded
                            =<< hook hookBin repo "bind" (spawnResult repo Null "implementer" "i1")
                    _ <- succeeded =<< hook hookBin repo "handback" (implementerBack repo)
                    piped <-
                        succeeded
                            =<< stateIn
                                bin
                                repo
                                (Text.unpack (ready ""))
                                ["handback", "implementer", "--slice", "s1"]
                    types <- loggedTypes bin repo
                    (piped, drop drove types, length (filter (== "slice_spawned") types))
                        `shouldBe` ( ["slice s1 handed back v1 done already: nothing written", "next: state next"]
                                   , ["span_started", "slice_handed_back", "span_ended"]
                                   , 1
                                   )

            it
                "record a worker's commits in its slice's worktree, and the slice's size at its merge"
                $ \repo -> do
                    _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
                    git repo ["worktree", "add", "-q", "-b", "s1", repo.root </> "s1"]
                    tree <- canonicalizePath (repo.root </> "s1")
                    let inTree = repo {work = tree}
                        headOf = fmap (takeWhile (/= '\n')) (gitOut inTree ["rev-parse", "HEAD"])
                    base <- headOf
                    _ <- succeeded =<< state bin repo ["slice", "worktree", "s1", tree]
                    brief <- succeeded =<< state bin repo ["brief", "implementer", "--slice", "s1"]
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "spawn"
                                (spawnedWith repo "implementer" "i1" (Text.unlines brief))
                    _ <-
                        succeeded
                            =<< hook hookBin repo "bind" (spawnResult repo Null "implementer" "i1")
                    commitLine inTree
                    commitLine inTree
                    head' <- headOf
                    _ <- succeeded =<< hook hookBin repo "handback" (implementerBack repo)
                    _ <- succeeded =<< state bin repo ["slice", "merged", "s1", head']
                    spans <-
                        succeeded
                            =<< state
                                bin
                                repo
                                [ "sql"
                                , "SELECT step, worktree, base_revision, head_revision, no_op FROM v_spans WHERE agent_role = 'implementer'"
                                ]
                    merges <-
                        succeeded
                            =<< state
                                bin
                                repo
                                ["sql", "SELECT slice, files, lines_added, lines_removed FROM v_slice_merges"]
                    (spans, merges)
                        `shouldBe` (
                                       [ "step\tworktree\tbase_revision\thead_revision\tno_op"
                                       , Text.intercalate
                                            "\t"
                                            ["implementers", Text.pack tree, Text.pack base, Text.pack head', "0"]
                                       ]
                                   , ["slice\tfiles\tlines_added\tlines_removed", "s1\t1\t2\t0"]
                                   )

            it "record no checkout for a worker whose worktree is gone" $ \repo -> do
                _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
                _ <-
                    succeeded =<< state bin repo ["slice", "worktree", "s1", repo.root </> "gone"]
                brief <- succeeded =<< state bin repo ["brief", "implementer", "--slice", "s1"]
                _ <-
                    succeeded
                        =<< hook
                            hookBin
                            repo
                            "spawn"
                            (spawnedWith repo "implementer" "i1" (Text.unlines brief))
                _ <-
                    succeeded
                        =<< hook hookBin repo "bind" (spawnResult repo Null "implementer" "i1")
                _ <- succeeded =<< hook hookBin repo "handback" (implementerBack repo)
                _ <- succeeded =<< state bin repo ["slice", "merged", "s1", replicate 40 'a']
                ( succeeded
                        =<< state
                            bin
                            repo
                            [ "sql"
                            , "SELECT worktree, base_revision, head_revision, (SELECT files FROM v_slice_merges) AS files FROM v_spans WHERE agent_role = 'implementer'"
                            ]
                    )
                    `shouldReturn` ["worktree\tbase_revision\thead_revision\tfiles", "\\N\t\\N\t\\N\t\\N"]

            it "record no head for a worker whose worktree is removed before it ends" $ \repo -> do
                _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
                git repo ["worktree", "add", "-q", "-b", "s1", repo.root </> "s1"]
                tree <- canonicalizePath (repo.root </> "s1")
                _ <- succeeded =<< state bin repo ["slice", "worktree", "s1", tree]
                brief <- succeeded =<< state bin repo ["brief", "implementer", "--slice", "s1"]
                _ <-
                    succeeded
                        =<< hook
                            hookBin
                            repo
                            "spawn"
                            (spawnedWith repo "implementer" "i1" (Text.unlines brief))
                _ <-
                    succeeded
                        =<< hook hookBin repo "bind" (spawnResult repo Null "implementer" "i1")
                git repo ["worktree", "remove", "--force", tree]
                _ <- succeeded =<< hook hookBin repo "handback" (implementerBack repo)
                ( succeeded
                        =<< state
                            bin
                            repo
                            [ "sql"
                            , "SELECT worktree IS NOT NULL, head_revision, status_code FROM v_spans WHERE agent_role = 'implementer'"
                            ]
                    )
                    `shouldReturn` ["worktree IS NOT NULL\thead_revision\tstatus_code", "1\t\\N\tok"]

            it "are silent off the branch the draft PR bound the run to" $ \repo -> do
                _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
                git repo ["checkout", "-q", "-b", "other"]
                said <- succeeded =<< hook hookBin repo "resume" (sessionStart repo)
                said `shouldBe` []

            it "are silent once the drafted PR is merged or closed" $ \repo -> do
                _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
                _ <-
                    succeeded
                        =<< hook hookBin repo "bind" (spawnResult repo Null "implementer" "a1")
                before <- logLines bin repo
                for_ ["MERGED", "CLOSED"] $ \over -> do
                    writeFile repo.prJson (pullRequest False over)
                    resumed <- succeeded =<< hook hookBin repo "resume" (sessionStart repo)
                    handed <-
                        succeeded =<< hook hookBin repo "handback" (handedBack repo "implementer")
                    (resumed, handed) `shouldBe` ([], [])
                after <- logLines bin repo
                after `shouldBe` before

            it
                "name the record by hand on a log of another version, as they record nothing there"
                $ \repo -> do
                    run <- startedRun bin repo
                    replaceByHand repo run 1 2
                    said <-
                        succeeded =<< hook hookBin repo "spawn" (spawnedAs repo Null "researcher" "a1")
                    replyField "context" said
                        `shouldSatisfy` maybe False ("state handback <role>" `Text.isInfixOf`)

            it "tell an event they do not read, as context" $ \repo -> do
                _ <- drive bin repo []
                run <- runOf bin repo
                appendByHand repo run 2 olderEvent
                said <- succeeded =<< hook hookBin repo "resume" (sessionStart repo)
                said `shouldSatisfy` mentions "seq 2, type fuel (schema_version 2)"

            it "show a lead its context under a state call" $ \repo -> do
                _ <- drive bin repo [Record ["fuel.set", "balanced"]]
                let limitsFile = repo.root </> "context.json"
                    limited = exporting "AGENT_CONTEXT_LIMITS" limitsFile repo
                writeFile
                    limitsFile
                    "{\"main\":{\"warn\":300000,\"stop\":400000},\"roles\":{},\"other\":{\"warn\":300000,\"stop\":400000}}"
                said <-
                    succeeded
                        =<< hook
                            hookBin
                            limited
                            "context"
                            ( calledShell
                                repo
                                "state next"
                                (object ["tokens" .= (189000 :: Int), "previous" .= (180000 :: Int)])
                            )
                replyField "context" said
                    `shouldBe` Just "context 189k · handover 300k · room 111k\n"

            it
                "tell once that the log does not read, at a call that tells its context and crosses a limit"
                $ \repo -> do
                    run <- goalRun bin repo
                    seq' <- (+ 1) <$> logLines bin repo
                    appendByHand repo run seq' olderEvent
                    let limitsFile = repo.root </> "context.json"
                        limited = exporting "AGENT_CONTEXT_LIMITS" limitsFile repo
                    writeFile
                        limitsFile
                        "{\"main\":{\"warn\":300000,\"stop\":400000},\"roles\":{},\"other\":{\"warn\":300000,\"stop\":400000}}"
                    said <-
                        succeeded
                            =<< hook
                                hookBin
                                limited
                                "context"
                                ( leadCalled
                                    "s1"
                                    repo
                                    "h1"
                                    "shell"
                                    (commandInput "state handover --reason context --summary s --next \"go on\"")
                                    410000
                                )
                    fmap (Text.count "cannot read") (replyField "context" said)
                        `shouldBe` Just 1

            it
                "log the lead's context at its handover and its successor's at its resume, once each, with no limits set"
                $ \repo -> do
                    run <- boundGoalRun bin hookBin repo
                    let handover = "state handover --reason context --summary s --next \"go on\""
                        resume = "state init --resume " <> Text.unpack run
                    -- As a refused handover's would: no handed_over logged yet.
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "context"
                                (leadCalled "s1" repo "h0" "shell" (commandInput handover) 140000)
                    _ <-
                        succeeded
                            =<< state
                                bin
                                repo
                                contextHandover
                    -- A call told twice, then a new call of the same command.
                    for_ ["h1", "h1", "h2"] $ \call ->
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "context"
                                (leadCalled "s1" repo call "shell" (commandInput handover) 150000)
                    _ <- resumedBy "s2" bin hookBin repo run
                    for_ ["r1", "r1", "r2"] $ \call ->
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "context"
                                (leadCalled "s2" repo call "shell" (commandInput resume) 20000)
                    shown <- succeeded =<< state bin repo ["show"]
                    rows <-
                        succeeded
                            =<< state
                                bin
                                repo
                                [ "sql"
                                , "SELECT type, data ->> '$.input_tokens' AS tokens FROM events WHERE type IN ('handover_context', 'resume_context') ORDER BY seq"
                                ]
                    (filter (Text.isInfixOf "context at ") shown, rows)
                        `shouldBe` (
                                       [ "  5 context at handover: 150000 tokens"
                                       , "  7 context at resume: 20000 tokens"
                                       ]
                                   , ["type\ttokens", "handover_context\t150000", "resume_context\t20000"]
                                   )

            it
                "log no context at a successor's handover when only its predecessor's handover logged"
                $ \repo -> do
                    run <- boundGoalRun bin hookBin repo
                    let handover = "state handover --reason context --summary s --next \"go on\""
                    -- s1 hands over, its context hook missed.
                    _ <-
                        succeeded
                            =<< state
                                bin
                                repo
                                contextHandover
                    _ <- resumedBy "s2" bin hookBin repo run
                    -- As s2's refused handover would: no handed_over of its own.
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "context"
                                (leadCalled "s2" repo "h1" "shell" (commandInput handover) 90000)
                    eventsOf ["handover_context"] repo run `shouldReturn` []

            it
                "log a successor's context at a plain state resume"
                $ \repo -> do
                    run <- boundGoalRun bin hookBin repo
                    _ <-
                        succeeded
                            =<< state
                                bin
                                repo
                                contextHandover
                    _ <- resumedBy "s2" bin hookBin repo run
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "context"
                                (leadCalled "s2" repo "r1" "shell" (commandInput "state resume") 20000)
                    eventsOf ["resume_context"] repo run
                        `shouldReturn` [("resume_context", object ["input_tokens" .= (20000 :: Int)])]

            it
                "log an artifact show of a stored file's seq as its load"
                $ \repo -> do
                    run <- goalRun bin repo
                    let plan = repo.notes </> "plan.md"
                    writeFile plan (replicate 400 'p')
                    seq' <- (+ 1) <$> logLines bin repo
                    _ <-
                        succeeded
                            =<< state bin repo ["artifact", plan, "--kind", "notes", "--tier", "useful"]
                    let shown = "state artifact show " <> Text.unpack run <> ":" <> show seq'
                    _ <-
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "context"
                                (leadCalled "s1" repo "a1" "shell" (commandInput shown) 90000)
                    eventsOf ["item_loaded"] repo run
                        `shouldReturn` [("item_loaded", object ["seq" .= seq', "tokens" .= (100 :: Int)])]

            it
                "log a read of an indexed file as its load, and nothing for a file no item indexes"
                $ \repo -> do
                    run <- goalRun bin repo
                    let plan = repo.notes </> "plan.md"
                        other = repo.notes </> "other.md"
                    writeFile plan (replicate 400 'p')
                    writeFile other "o\n"
                    seq' <- (+ 1) <$> logLines bin repo
                    _ <-
                        succeeded
                            =<< state bin repo ["artifact", plan, "--kind", "notes", "--tier", "useful"]
                    for_ [plan, other] $ \path ->
                        succeeded
                            =<< hook
                                hookBin
                                repo
                                "context"
                                ( leadCalled
                                    "s1"
                                    repo
                                    (Text.pack path)
                                    "read"
                                    (object ["file_path" .= path])
                                    90000
                                )
                    loaded <- eventsOf ["item_loaded"] repo run
                    shown <- succeeded =<< state bin repo ["show"]
                    (loaded, filter (Text.isInfixOf "loaded the item") shown)
                        `shouldBe` ( [("item_loaded", object ["seq" .= seq', "tokens" .= (100 :: Int)])]
                                   ,
                                       [ "  "
                                            <> Text.pack (show (seq' + 1))
                                            <> " loaded the item at seq "
                                            <> Text.pack (show seq')
                                            <> ", ~100 tokens"
                                       ]
                                   )

            it
                "log the sql the packet printed for a note as its load, and nothing for another query"
                $ \repo -> do
                    run <- goalRun bin repo
                    seq' <- (+ 1) <$> logLines bin repo
                    _ <-
                        succeeded
                            =<< state bin repo ["note", "--tier", "useful", "--topic", "traps", "a", "note"]
                    packet <- succeeded =<< state bin repo ["resume"]
                    let printedLoad =
                            [ Text.unpack (snd (Text.breakOn "state sql" l))
                            | l <- packet
                            , "state sql \"select text from notes" `Text.isInfixOf` l
                            ]
                    for_
                        ( zip
                            ["l1", "l2" :: Text]
                            (printedLoad <> ["state sql \"select text from notes\""])
                        )
                        $ \(call, command) ->
                            succeeded
                                =<< hook
                                    hookBin
                                    repo
                                    "context"
                                    (leadCalled "s1" repo call "shell" (commandInput command) 90000)
                    loaded <- eventsOf ["item_loaded"] repo run
                    (length printedLoad, loaded)
                        `shouldBe` (1, [("item_loaded", object ["seq" .= seq', "tokens" .= (2 :: Int)])])

            it
                "records a restart of the lead's resumed session, so its lost child is sent again"
                $ \repo -> do
                    c1 <- childAtWork bin repo
                    resumed <- succeeded =<< hook hookBin repo "resume" (sessionFrom "resume" repo)
                    resumed `shouldSatisfy` mentions "restarted"
                    lost <- succeeded =<< state bin repo ["next"]
                    take 1 lost
                        `shouldBe` [ "RESUME "
                                        <> c1
                                        <> " lost at a restart: a fresh engineer with its spawn prompt"
                                        <> resumeTail c1
                                   ]

            it "records no restart at a compaction, which keeps the lead's child" $ \repo -> do
                _ <- childAtWork bin repo
                compacted <-
                    succeeded =<< hook hookBin repo "resume" (sessionFrom "compact" repo)
                compacted `shouldSatisfy` (not . mentions "restarted")

            it "bind a cleared lead's new session to its run, and tell it the next step" $ \repo -> do
                _ <- drive bin repo [Record ["fuel.set", "balanced"]]
                run <- runOf bin repo
                -- /clear opens a new session: a new session id, the old one's run.
                cleared <-
                    succeeded =<< hook hookBin repo "resume" (sessionIn "s2" "clear" repo)
                rows <- storedRows repo run
                ( mentions "step: gather" cleared
                    , [ (session, field "source" payload)
                      | (_, _, "session_started", _, session, _, _, raw) <- rows
                      , Just payload <- [Aeson.decodeStrictText raw]
                      , field "source" payload == Just "clear"
                      ]
                    )
                    `shouldBe` (True, [(Just "s2", Just "clear")])

            it
                "records a restart when a new session's state init resumes the run, so its lost child is sent again"
                $ \repo -> do
                    let resumedIn session = do
                            printed <- succeeded =<< state bin repo ["init", "--notes", repo.notes]
                            succeeded
                                =<< hook
                                    hookBin
                                    repo
                                    "bind"
                                    ( ranShellIn
                                        session
                                        repo
                                        Null
                                        ("state init --notes " <> repo.notes)
                                        printed
                                    )
                    parent <- tenXAtFanOut bin repo
                    _ <- resumedIn "s1"
                    w1 <- worktree repo "w1"
                    c1 <- childRun bin w1 parent "n1" "t1"
                    sameSession <- resumedIn "s1"
                    newSession <- resumedIn "s2"
                    lost <- succeeded =<< state bin repo ["next"]
                    logged <- eventsOf ["restarted"] repo parent
                    (sameSession, newSession, length logged, take 1 lost)
                        `shouldBe` ( []
                                   , []
                                   , 1
                                   ,
                                       [ "RESUME "
                                            <> c1
                                            <> " lost at a restart: a fresh engineer with its spawn prompt"
                                            <> resumeTail c1
                                       ]
                                   )

            it "records no second restart at a startup, once no child is at work" $ \repo -> do
                _ <- childAtWork bin repo
                _ <- succeeded =<< hook hookBin repo "resume" (sessionFrom "resume" repo)
                again <- succeeded =<< hook hookBin repo "resume" (sessionFrom "startup" repo)
                again `shouldSatisfy` (not . mentions "restarted")

            it "exit 2 on stdin that is no hook event" $ \repo -> do
                said <- hook hookBin repo "resume" "not json"
                said.code `shouldBe` 2
