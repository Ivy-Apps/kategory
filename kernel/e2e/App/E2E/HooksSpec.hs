{- | The e2e scenarios of #360 on the built @state@ binary: the hooks: what they
record and tell.
-}
module App.E2E.HooksSpec (spec) where

import App.E2E.Drive
import App.E2E.Harness
import App.E2E.Testlib.StoreRows (
    appendByHand,
    olderEvent,
    replaceByHand,
    storedRows,
 )
import App.Testlib.World (ready)
import Control.Applicative ((<|>))
import Data.Aeson (Value (Null, String), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Run.Testlib.RunGen (resumeTail)
import Shared.Testlib.Files (modeOf)
import System.Directory (canonicalizePath)
import System.Environment (getEnv)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

spec :: Spec
spec = stateSpec $ \bin hookBin -> do
    describe "the hooks" $ do
        it "are silent in a worktree with no run" $ \repo -> do
            said <- hook hookBin repo "resume" (sessionStart repo)
            (said.code, said.out) `shouldBe` (0, [])

        -- The first to write there on a new machine: a session starts before its run.
        it "create the state folder for the user only, keeping a session's model" $ \repo -> do
            _ <-
                hooked hookBin repo "resume" $
                    hookEvent
                        repo
                        Null
                        [ "event" .= String "sessionStart"
                        , "source" .= String "startup"
                        , "request_model" .= String "claude-opus-5-5"
                        ]

            let home = repo.root </> ".local" </> "state"
            traverse modeOf [home, home </> "state"] `shouldReturn` [0o700, 0o700]

        it "tell a resumed session where its run stands" $ \repo -> do
            _ <- drive bin repo [Record ["fuel.set", "balanced"]]
            said <- hooked hookBin repo "resume" (sessionStart repo)
            said `shouldSatisfy` mentions "step: gather"

        it "record a hand-back seen twice once, appending what they recorded" $ \repo -> do
            _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
            implementerBound bin hookBin repo
            before <- logLines bin repo
            first <- hooked hookBin repo "handback" (implementerBack repo)
            once <- logLines bin repo
            again <- hooked hookBin repo "handback" (implementerBack repo)
            twice <- logLines bin repo
            first `shouldSatisfy` mentions "state: recorded"
            once `shouldSatisfy` (> before)
            (again, twice) `shouldBe` ([], once)

        it
            "record a refused hand-back's Gap: and Decided: lines once, its piped retry's too"
            $ \repo -> do
                _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
                implementerBound bin hookBin repo
                let noted = "Gap: setup tool papercut slow grep\nDecided: kept SQLite\n"
                    linesLogged =
                        map (\(kind, payload) -> (kind, field "text" payload <|> field "words" payload))
                            <$> (eventsOf ["gap", "decision"] repo =<< runOf bin repo)
                    once =
                        [("gap", Just (String "slow grep")), ("decision", Just (String "kept SQLite"))]
                _ <-
                    hooked hookBin repo "handback" $
                        reportedBy
                            repo
                            (worker "i1" "implementer")
                            ("READY done\nTouches: kernel src\n" <> noted)
                refused <- linesLogged
                handedBefore <- filter (== "slice_handed_back") <$> loggedTypes bin repo
                _ <- pipedBack bin repo ["implementer", "--slice", "s1"] (ready "" <> noted)
                retried <- linesLogged
                handedAfter <- filter (== "slice_handed_back") <$> loggedTypes bin repo
                (refused, handedBefore, retried, handedAfter)
                    `shouldBe` (once, [], once, ["slice_handed_back"])

        it
            "and the lead recording one slice's spawn and hand-back log each once"
            $ \repo -> do
                -- The lead records s1's spawn as it draws it ('atImplement').
                _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
                drove <- length <$> loggedTypes bin repo
                implementerBound bin hookBin repo
                _ <- hooked hookBin repo "handback" (implementerBack repo)
                piped <- pipedBack bin repo ["implementer", "--slice", "s1"] (ready "")
                types <- loggedTypes bin repo
                (piped, drop drove types, length (filter (== "slice_spawned") types))
                    `shouldBe` ( ["slice s1 handed back v1 done already: nothing written", "next: state next"]
                               , ["span_started", "span_bound", "slice_handed_back", "span_ended"]
                               , 1
                               )

        it
            "record a worker's commits in its slice's worktree, and the slice's size at its merge"
            $ \repo -> do
                _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
                tree <- sliceWorktree bin repo
                let inTree = repo {work = tree}
                    headOf = fmap (takeWhile (/= '\n')) (gitOut inTree ["rev-parse", "HEAD"])
                base <- headOf
                implementerBound bin hookBin repo
                commitLine inTree
                commitLine inTree
                head' <- headOf
                _ <- hooked hookBin repo "handback" (implementerBack repo)
                _ <- called bin repo ["slice", "merged", "s1", head']
                spans <-
                    called
                        bin
                        repo
                        [ "sql"
                        , "SELECT step, worktree, base_revision, head_revision, no_op FROM v_spans WHERE agent_role = 'implementer'"
                        ]
                merges <-
                    called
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
            _ <- called bin repo ["slice", "worktree", "s1", repo.root </> "gone"]
            implementerBound bin hookBin repo
            _ <- hooked hookBin repo "handback" (implementerBack repo)
            _ <- called bin repo ["slice", "merged", "s1", replicate 40 'a']
            called
                bin
                repo
                [ "sql"
                , "SELECT worktree, base_revision, head_revision, (SELECT files FROM v_slice_merges) AS files FROM v_spans WHERE agent_role = 'implementer'"
                ]
                `shouldReturn` ["worktree\tbase_revision\thead_revision\tfiles", "\\N\t\\N\t\\N\t\\N"]

        it "record no head for a worker whose worktree is removed before it ends" $ \repo -> do
            _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
            tree <- sliceWorktree bin repo
            implementerBound bin hookBin repo
            git repo ["worktree", "remove", "--force", tree]
            _ <- hooked hookBin repo "handback" (implementerBack repo)
            called
                bin
                repo
                [ "sql"
                , "SELECT worktree IS NOT NULL, head_revision, status_code FROM v_spans WHERE agent_role = 'implementer'"
                ]
                `shouldReturn` ["worktree IS NOT NULL\thead_revision\tstatus_code", "1\t\\N\tok"]

        it "are silent off the branch the draft PR bound the run to" $ \repo -> do
            _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
            git repo ["checkout", "-q", "-b", "other"]
            said <- hooked hookBin repo "resume" (sessionStart repo)
            said `shouldBe` []

        it "are silent once the drafted PR is merged or closed" $ \repo -> do
            _ <- drive bin repo (Record ["fuel.set", "balanced"] : atImplement)
            _ <- hooked hookBin repo "bind" (spawnResult repo Null "implementer" "a1")
            before <- logLines bin repo
            for_ ["MERGED", "CLOSED"] $ \over -> do
                writeFile repo.prJson (pullRequest False over)
                resumed <- hooked hookBin repo "resume" (sessionStart repo)
                handed <- hooked hookBin repo "handback" (handedBack repo "implementer")
                (resumed, handed) `shouldBe` ([], [])
            after <- logLines bin repo
            after `shouldBe` before

        it
            "name the record by hand on a log of another version, as they record nothing there"
            $ \repo -> do
                run <- startedRun bin repo
                replaceByHand (storeOf repo) run 1 2
                said <-
                    hooked hookBin repo "spawn" (spawnedAs repo Null "researcher" "a1")
                replyField "context" said
                    `shouldSatisfy` any ("state handback <role>" `Text.isInfixOf`)

        it "tell an event they do not read, as context" $ \repo -> do
            _ <- drive bin repo []
            run <- runOf bin repo
            appendByHand (storeOf repo) run 2 olderEvent
            said <- hooked hookBin repo "resume" (sessionStart repo)
            said `shouldSatisfy` mentions "seq 2, type fuel (schema_version 2)"

        it "show a lead its context under a state call" $ \repo -> do
            _ <- drive bin repo [Record ["fuel.set", "balanced"]]
            limited <- withLimits repo
            said <-
                hooked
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

        it "drain chief from 180k, by the limits the harness ships" $ \repo -> do
            shipped <- getEnv "SHIPPED_CONTEXT_LIMITS"
            run <- fleetRun bin hookBin repo
            let limited = exporting "AGENT_CONTEXT_LIMITS" shipped repo
                shownAt call tokens = do
                    said <-
                        succeeded
                            =<< hook
                                hookBin
                                limited
                                "context"
                                (leadCalled "s1" repo call "shell" (commandInput "state next") tokens)
                    drains <- eventsOf ["drain_started"] repo run
                    pure (Text.takeWhile (/= '\n') <$> replyField "context" said, length drains)

            below <- shownAt "c1" 179000
            atLimit <- shownAt "c2" 180000

            (below, atLimit)
                `shouldBe` ( (Just "context 179k · handover 180k · room 1k", 0)
                           , (Just "context 180k · draining · hard stop 600k", 1)
                           )

        it
            "tell once that the log does not read, at a call that tells its context and crosses a limit"
            $ \repo -> do
                run <- goalRun bin repo
                seq' <- (+ 1) <$> logLines bin repo
                appendByHand (storeOf repo) run seq' olderEvent
                limited <- withLimits repo
                said <- shellTold hookBin limited "s1" "h1" handoverCall 410000
                fmap (Text.count "cannot read") (replyField "context" said)
                    `shouldBe` Just 1

        it
            "log the lead's context at its handover and its successor's at its resume, once each, with no limits set"
            $ \repo -> do
                run <- boundGoalRun bin hookBin repo
                let resume = "state init --resume " <> Text.unpack run
                -- As a refused handover's would: no handed_over logged yet.
                _ <- shellTold hookBin repo "s1" "h0" handoverCall 140000
                _ <- called bin repo contextHandover
                -- A call told twice, then a new call of the same command.
                for_ ["h1", "h1", "h2"] $ \call ->
                    shellTold hookBin repo "s1" call handoverCall 150000
                _ <- resumedBy "s2" bin hookBin repo run
                for_ ["r1", "r1", "r2"] $ \call ->
                    shellTold hookBin repo "s2" call resume 20000
                shown <- called bin repo ["show"]
                rows <-
                    called
                        bin
                        repo
                        [ "sql"
                        , "SELECT type, data ->> '$.input_tokens' AS tokens FROM events WHERE type IN ('handover_context', 'resume_context') ORDER BY seq"
                        ]
                (filter (Text.isInfixOf "context at ") shown, rows)
                    `shouldBe` (
                                   [ "  5 context at handover: 150000 tokens"
                                   , "  9 context at resume: 20000 tokens"
                                   ]
                               , ["type\ttokens", "handover_context\t150000", "resume_context\t20000"]
                               )

        it
            "log no context at a successor's handover when only its predecessor's handover logged"
            $ \repo -> do
                run <- boundGoalRun bin hookBin repo
                -- s1 hands over, its context hook missed.
                _ <- called bin repo contextHandover
                _ <- resumedBy "s2" bin hookBin repo run
                -- As s2's refused handover would: no handed_over of its own.
                _ <- shellTold hookBin repo "s2" "h1" handoverCall 90000
                eventsOf ["handover_context"] repo run `shouldReturn` []

        it
            "let a subagent that takes a run over in its predecessor's session spawn again"
            $ \repo -> do
                limited <- exporting "STATE_SESSION" "s1" <$> withLimits repo
                _ <-
                    drive bin repo $
                        Record ["fuel.set", "balanced"]
                            : toSliceStep
                                <> [Slicing ["add", "s1", "Build", "it"], Record ["slice.done"]]
                _ <- called bin repo ["record", "instructed", "goal", "ship the fix"]
                run <- runOf bin repo
                let engineer = (`worker` "engineer")
                    spawnBy agent =
                        hooked
                            hookBin
                            limited
                            "route"
                            (spawnedAs repo (engineer agent) "implementer" "i1")
                    spawnLines = filter ("SPAWN " `Text.isPrefixOf`) <$> called bin limited ["next"]
                _ <- resumedAs "s1" (engineer "e1") bin hookBin limited run
                _ <-
                    hooked hookBin limited "context" $
                        shellDone
                            "s1"
                            repo
                            (engineer "e1")
                            "ls"
                            []
                            (object ["tokens" .= (310000 :: Int)])
                _ <- called bin limited contextHandover
                held <- (,) <$> spawnLines <*> (replyField "decision" <$> spawnBy "e1")

                _ <- resumedAs "s1" (engineer "e2") bin hookBin limited run

                advised <- spawnLines
                routed <- spawnBy "e2"
                (held, advised, routed)
                    `shouldBe` ( ([], Just "deny")
                               , ["SPAWN implementer --slice s1 background: yes"]
                               , []
                               )

        it
            "log a successor's context at a plain state resume"
            $ \repo -> do
                run <- boundGoalRun bin hookBin repo
                _ <- called bin repo contextHandover
                _ <- resumedBy "s2" bin hookBin repo run
                _ <- shellTold hookBin repo "s2" "r1" "state resume" 20000
                eventsOf ["resume_context"] repo run
                    `shouldReturn` [("resume_context", object ["input_tokens" .= (20000 :: Int)])]

        it
            "log a show of a stored file's seq as its load"
            $ \repo -> do
                run <- goalRun bin repo
                let plan = repo.notes </> "plan.md"
                writeFile plan (replicate 400 'p')
                seq' <- (+ 1) <$> logLines bin repo
                _ <-
                    called bin repo ["artifact", plan, "--kind", "notes", "--tier", "useful"]
                let shown = "state show " <> Text.unpack run <> ":" <> show seq'
                _ <- shellTold hookBin repo "s1" "a1" shown 90000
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
                    called bin repo ["artifact", plan, "--kind", "notes", "--tier", "useful"]
                for_ [plan, other] $ \path ->
                    hooked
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
                shown <- called bin repo ["show"]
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
            "log the show the packet printed for a note as its load, and nothing for a query"
            $ \repo -> do
                run <- goalRun bin repo
                seq' <- (+ 1) <$> logLines bin repo
                _ <-
                    called bin repo ["note", "--tier", "useful", "--topic", "traps", "a", "note"]
                packet <- called bin repo ["resume"]
                let printedLoad =
                        [ Text.unpack (snd (Text.breakOn "state show" l))
                        | l <- packet
                        , "note \"traps\"" `Text.isInfixOf` l
                        ]
                for_
                    ( zip
                        ["l1", "l2" :: Text]
                        (printedLoad <> ["state sql \"select text from notes\""])
                    )
                    $ \(call, command) ->
                        shellTold hookBin repo "s1" call command 90000
                loaded <- eventsOf ["item_loaded"] repo run
                (length printedLoad, loaded)
                    `shouldBe` (1, [("item_loaded", object ["seq" .= seq', "tokens" .= (2 :: Int)])])

        it
            "records a restart of the lead's resumed session, so its lost child is sent again"
            $ \repo -> do
                c1 <- childAtWork bin repo
                resumed <- hooked hookBin repo "resume" (sessionFrom "resume" repo)
                resumed `shouldSatisfy` mentions "restarted"
                lost <- called bin repo ["next"]
                take 1 lost
                    `shouldBe` [ "RESUME "
                                    <> c1
                                    <> " lost at a restart: a fresh engineer with its spawn prompt"
                                    <> resumeTail c1
                               ]

        it "list a worker the resumed session lost under lost at a restart" $ \repo -> do
            run <- goalRun bin repo
            _ <-
                hooked hookBin repo "spawn" $
                    spawnedWith repo "researcher" "a1" "Fuel: Max\nTopic: the store"
            _ <- hooked hookBin repo "resume" (sessionFrom "resume" repo)

            packet <- called bin repo ["resume"]

            take 2 (dropWhile (not . Text.isPrefixOf "lost at a restart") packet)
                `shouldBe` [ "lost at a restart (1):"
                           , "  " <> run <> ":3 researcher - Topic: the store"
                           ]

        it "records no restart at a compaction, which keeps the lead's child" $ \repo -> do
            _ <- childAtWork bin repo
            compacted <- hooked hookBin repo "resume" (sessionFrom "compact" repo)
            compacted `shouldSatisfy` (not . mentions "restarted")

        it "bind a cleared lead's new session to its run, and tell it the next step" $ \repo -> do
            _ <- drive bin repo [Record ["fuel.set", "balanced"]]
            run <- runOf bin repo
            -- /clear opens a new session: a new session id, the old one's run.
            cleared <- hooked hookBin repo "resume" (sessionIn "s2" "clear" repo)
            rows <- storedRows (storeOf repo) run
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
                        printed <- called bin repo ["init", "--notes", repo.notes]
                        hooked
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
                (_, c1) <- childOn bin repo parent 1 "t1"
                sameSession <- resumedIn "s1"
                newSession <- resumedIn "s2"
                lost <- called bin repo ["next"]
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
            _ <- hooked hookBin repo "resume" (sessionFrom "resume" repo)
            again <- hooked hookBin repo "resume" (sessionFrom "startup" repo)
            again `shouldSatisfy` (not . mentions "restarted")

        it "deny a lead's init of its own run's child, and let its subagent's be" $ \repo -> do
            run <- leadRun bin hookBin repo []
            let child =
                    "state init --notes "
                        <> Text.pack (repo.root </> "child")
                        <> " --parent "
                        <> run

            lead <- hooked hookBin repo "route" (ranIn repo Null child)
            subagent <-
                hooked hookBin repo "route" (ranIn repo (worker "a1" "review-lead") child)

            (replyField "decision" lead, subagent) `shouldBe` (Just "deny", [])
            replyField "reason" lead
                `shouldSatisfy` any
                    ("fix: spawn the child's role with that line as its brief" `Text.isInfixOf`)

        it "exit 2 on stdin that is no hook event" $ \repo -> do
            said <- hook hookBin repo "resume" "not json"
            said.code `shouldBe` 2

-- | The lead spawns slice s1's implementer @i1@ on its brief, and its result binds it.
implementerBound :: FilePath -> FilePath -> Repo -> IO ()
implementerBound bin hookBin repo = do
    brief <- called bin repo ["brief", "implementer", "--slice", "s1"]
    spawnBoundWith hookBin repo "implementer" "i1" (Text.unlines brief)

-- | A worktree on a new branch @s1@, recorded as slice s1's: its path.
sliceWorktree :: FilePath -> Repo -> IO FilePath
sliceWorktree bin repo = do
    git repo ["worktree", "add", "-q", "-b", "s1", repo.root </> "s1"]
    tree <- canonicalizePath (repo.root </> "s1")
    tree <$ called bin repo ["slice", "worktree", "s1", tree]

-- | The repo with context limits exported: a warning at 300k tokens, a stop at 400k.
withLimits :: Repo -> IO Repo
withLimits repo = do
    writeFile
        limitsFile
        "{\"main\":{\"warn\":300000,\"stop\":400000},\"roles\":{},\"other\":{\"warn\":300000,\"stop\":400000}}"
    pure (exporting "AGENT_CONTEXT_LIMITS" limitsFile repo)
  where
    limitsFile = repo.root </> "context.json"

-- | The context hook at this session's lead call of this shell command, at this many tokens: what it says.
shellTold :: FilePath -> Repo -> Text -> Text -> String -> Int -> IO [Text]
shellTold hookBin repo session call command =
    hooked hookBin repo "context"
        . leadCalled session repo call "shell" (commandInput command)

-- | The lead's shell command that 'contextHandover' stands for.
handoverCall :: String
handoverCall = "state handover --reason context --summary s --next \"go on\""
