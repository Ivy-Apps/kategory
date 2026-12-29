{- | The e2e scenarios of #360 on the built @state@ binary: the store:
hand-edited and retired rows, kernel.db, UTF-8, and the read side.
-}
module App.E2E.StoreSpec (spec) where

import App.E2E.Drive
import App.E2E.Harness
import App.E2E.Testlib.StoreRows (
    OlderEvent (..),
    appendByHand,
    olderEvent,
    olderOf,
    storedRows,
 )
import App.Testlib.Projected (projectionRows, projectionTables, relationsHeld)
import App.Testlib.Store (listItems, rowsUnder)
import Control.Monad (replicateM, replicateM_, void)
import Data.Aeson (Value (Number, String), object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.Either (rights)
import Data.Foldable (for_)
import Data.List (sort)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time (NominalDiffTime)
import Data.Traversable (for)
import Database.SQLite.Simple qualified as SQLite
import Engine.Store.Effects.Impl.Connection (busyWait)
import Engine.Store.Relation qualified as Relation
import Shared.Effects.Impl.Clock (sleepIO)
import Shared.Show (jsonText)
import Shared.Testlib.Concurrently (allAtOnce, bothAtOnce)
import System.Directory (
    createDirectoryIfMissing,
    doesFileExist,
    findExecutable,
 )
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (
    Spec,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = stateSpec $ \bin hookBin -> do
    for_
        [ ("a newer version of its type", olderEvent)
        , ("a type this state does not know", OlderEvent 1 "from_a_newer_state" "{}")
        ]
        $ \(what, bad@(OlderEvent version kind _)) ->
            it
                ( "names a bad event, "
                    <> what
                    <> ", and refuses its run alone, appending nothing"
                )
                $ \repo -> do
                    _ <- drive bin repo []
                    run <- runOf bin repo
                    elsewhere <- worktree repo "w1"
                    let other = elsewhere {notes = repo.root </> "n1"}
                    otherRun <- startedRun bin other
                    appendByHand (storeOf repo) run 2 bad
                    before <- storedRows (storeOf repo) run

                    for_ [("next", []), ("show", []), ("record", ["fuel.set", "max"])] $ \(sub, args) -> do
                        refused <- state bin repo (sub : args)
                        (refused.code, refused.err)
                            `shouldBe` ( 2
                                       ,
                                           [ "state "
                                                <> Text.pack sub
                                                <> ": run "
                                                <> run
                                                <> " has an event this state cannot read - seq 2, type "
                                                <> kind
                                                <> " (schema_version "
                                                <> Text.pack (show version)
                                                <> ")"
                                           , "fix: upgrade state"
                                           ]
                                       )
                    worked <- driveOn bin other [Record ["fuel.set", "max"]]

                    storedRows (storeOf repo) run `shouldReturn` before
                    runOf bin other `shouldReturn` otherRun
                    worked `shouldSatisfy` any ("fuel.set -> " `Text.isPrefixOf`)

    it "tells chief its run from another worktree" $ \repo -> do
        run <- fleetRun bin hookBin repo
        elsewhere <- worktree repo "w1"

        checked <- chiefCheck bin elsewhere "s1"

        (checked.code, checked.out, checked.err) `shouldBe` (0, [run], [])

    it "refuses a session of no fleet run as chief" $ \repo -> do
        _ <- fleetRun bin hookBin repo
        elsewhere <- worktree repo "w1"

        refused <- chiefCheck bin elsewhere "s2"

        (refused.code, refused.out, take 1 refused.err)
            `shouldBe` (2, [], ["state chief: session s2 - it started or took over no fleet run"])

    it "logs a launch from another worktree to chief's run" $ \repo -> do
        run <- fleetRun bin hookBin repo
        elsewhere <- worktree repo "w1"

        _ <-
            called
                bin
                (exporting "STATE_SESSION" "s1" elsewhere)
                ( ["chief", "launched", "--repo", "acme/widget", "--worktree", "/wt/a"]
                    <> ["--branch", "feat-a", "--title", "main work", "--session", "s9"]
                )

        launched <- eventsOf ["launched"] repo run
        length launched `shouldBe` 1

    it
        "tells a session cleared of its fleet run the query that finds the live run to resume"
        $ \repo -> do
            run <- fleetRun bin hookBin repo
            other <- worktree repo "w1"
            _ <- startedRun bin other {notes = repo.root </> "n1"}
            ended <- worktree repo "w2"
            _ <- startedIn bin ended ["--notes", repo.root </> "n2", "--flow", "fleet"]
            _ <-
                driveOn
                    bin
                    ended
                    [ Record ["fuel.set", "low"]
                    , Record ["fleet.enough"]
                    , Record ["fleet/notes.done"]
                    ]

            refused <- chiefCheck bin repo "s2"
            found <-
                for (mapMaybe sqlLoaded refused.err) $ \query ->
                    called bin repo ["sql", Text.unpack query]

            map (map firstCell) found `shouldBe` [["id", run]]

    it "dumps a row it cannot read raw, its columns as stored" $ \repo -> do
        _ <- drive bin repo []
        run <- runOf bin repo
        appendByHand (storeOf repo) run 2 olderEvent
        rows <- dumpOf bin repo run
        drop 1 rows
            `shouldBe` [ "{\"run_id\":\""
                            <> run
                            <> "\",\"seq\":2,\"schema_version\":2,\"type\":\"fuel\",\"time\":\"2025-11-21T00:00:00.000Z\",\"session_id\":null,\"head_sha\":null,\"hook_digest\":null,\"data\":{}}"
                       ]

    it
        "reads a store holding a retired chief run among others: sql and tasks work, the chief run folded to nothing"
        $ \repo -> do
            _ <- drive bin repo []
            run <- runOf bin repo
            onStore repo $ \c -> do
                SQLite.execute_
                    c
                    "INSERT INTO runs (id, flow, notes_dir, created_at) VALUES ('chief-run', 'chief', '/elsewhere/chief-run','2025-11-21T00:00:00.000Z')"
                -- Rebuild every projection from the log, as a newer kernel's first read does.
                SQLite.execute_ c "DELETE FROM projection_versions"
            for_
                ( zip
                    [1 ..]
                    [ OlderEvent
                        1
                        "started"
                        "{\"flow\":\"chief\",\"notes_dir\":\"/elsewhere/chief-run\",\"worktree\":\"/elsewhere\",\"principal\":{\"kind\":\"user\",\"shape\":{\"kind\":\"own_pr\"}},\"interface\":[]}"
                    , OlderEvent
                        1
                        "suspended"
                        "{\"request\":\"r1\",\"summary\":\"the architect gathers\"}"
                    , OlderEvent 1 "focused" "{\"request\":\"r2\"}"
                    ]
                )
                (uncurry (appendByHand (storeOf repo) "chief-run"))
            runs <-
                called bin repo ["sql", "SELECT id, flow FROM runs ORDER BY created_at"]
            tasks <- called bin repo ["tasks"]
            runs `shouldBe` ["id\tflow", "chief-run\tchief", run <> "\tengineer"]
            -- The id holds non-hex letters: a hex id such as "c1" can
            -- appear in the temp dir's random suffix that tasks prints.
            tasks `shouldSatisfy` (not . mentions "chief-run")

    it "reads a live run holding rows of the types retired with the chief flow" $ \repo -> do
        _ <- drive bin repo []
        run <- runOf bin repo
        for_
            ( zip
                [2 ..]
                [ OlderEvent
                    1
                    "suspended"
                    "{\"request\":\"r1\",\"summary\":\"the architect gathers\"}"
                , OlderEvent 1 "focused" "{\"request\":\"r1\"}"
                , OlderEvent 1 "target" "{}"
                ]
            )
            (uncurry (appendByHand (storeOf repo) run))
        tasks <- state bin repo ["tasks"]
        (tasks.code, tasks.err) `shouldBe` (0, [])

    it
        "reads a store holding a review run of the retired tier, group and judge steps: report and dump work"
        $ \repo -> do
            _ <- drive bin repo []
            -- The rows ReplaySpec folds: resume's refusal of them is pinned there.
            rows <- Text.lines <$> Text.readFile "golden/replay/review-judged.jsonl"
            onStore repo $ \c ->
                SQLite.execute_
                    c
                    "INSERT INTO runs (id, flow, notes_dir, created_at) VALUES ('old-review', 'review', '/elsewhere/old-review','2026-11-13T00:00:00.000Z')"
            for_
                (zip [1 ..] rows)
                (uncurry (appendByHand (storeOf repo) "old-review") . fmap olderOf)
            reports <- traverse (\name -> state bin repo ["report", name]) ["runs", "steps"]
            [(ran.code, ran.err) | ran <- reports] `shouldBe` replicate 2 (0, [])
            oldRows <- dumpOf bin repo "old-review"
            length oldRows `shouldBe` length rows

    it "keeps kernel.db byte for byte, its runs written to kernel-v2.db" $ \repo -> do
        let old = takeDirectory (storeOf repo) </> "kernel.db"
            bytes = "SQLite format 3\NULan older kernel's store"
        createDirectoryIfMissing True (takeDirectory old)
        LBS8.writeFile old bytes
        _ <- drive bin repo []
        _ <- called bin repo ["record", "gap", "--source", "harness", "a gap"]
        _ <- called bin repo ["void", "2", "logged", "in", "error"]
        types <- loggedTypes bin repo
        stored <- doesFileExist (storeOf repo)
        kept <- LBS8.readFile old
        (types, stored, kept) `shouldBe` (["started", "gap", "voided"], True, bytes)

    describe "reads and writes UTF-8 under LC_ALL=C" $ do
        it "records a gap's non-ASCII words and shows them unchanged" $ \repo -> do
            _ <- drive bin repo []
            _ <-
                called
                    bin
                    (cLocale repo)
                    ["record", "gap", "--source", "harness", "--severity", "blocker", "café ✓ 日本"]
            shown <- called bin (cLocale repo) ["show"]
            resumed <- called bin (cLocale repo) ["resume"]
            ( any ("\"café ✓ 日本\"" `Text.isInfixOf`) shown
                , any ("\"café ✓ 日本\"" `Text.isSuffixOf`) resumed
                )
                `shouldBe` (True, True)

        it
            "refuses an argument that is not UTF-8 by its position, exit 2, writing nothing"
            $ \repo -> do
                _ <- drive bin repo []
                before <- logLines bin repo
                sh <- fromMaybe (error "no sh on PATH") <$> findExecutable "sh"
                -- A raw byte reaches argv only through a shell: a Haskell String encodes it.
                (exit, out, err) <-
                    readCreateProcessWithExitCode
                        ( proc
                            sh
                            ["-c", "exec \"$0\" record gap \"$(printf 'a\\377b')\" --source harness", bin]
                        )
                            { cwd = Just repo.work
                            , env = Just (cLocale repo).env
                            }
                        ""
                after <- logLines bin repo
                (exit, out, Text.lines (Text.pack err), after - before)
                    `shouldBe` ( ExitFailure 2
                               , ""
                               , ["state argv: argument 3 - not UTF-8", "fix: pass each argument as UTF-8"]
                               , 0
                               )

        -- A guard: stdin is read as bytes and decoded as UTF-8 already.
        it "keeps a hand-back's non-ASCII words piped on stdin" $ \repo -> do
            _ <-
                drive
                    bin
                    repo
                    [ Record ["fuel.set", "balanced"]
                    , Record ["gather.research"]
                    , Spawn "researcher"
                    ]
            _ <-
                hooked
                    hookBin
                    (cLocale repo)
                    "handback"
                    ( reportedBack
                        repo
                        "researcher"
                        (researched <> "Gap: harness tool papercut café ✓ 日本\n")
                    )
            shown <- called bin (cLocale repo) ["show"]
            shown `shouldSatisfy` any ("tool papercut \"café ✓ 日本\"" `Text.isInfixOf`)

        it "starts a run in a worktree whose path git prints with non-ASCII bytes" $ \repo -> do
            w <- cLocale <$> worktree repo "café"
            run <- startedIn bin w ["--notes", repo.root </> "w-notes"]
            shown <- called bin w ["show"]
            shown `shouldSatisfy` any (("run: " <> run) `Text.isPrefixOf`)

    for_ lawRuns $ \(name, setUp) ->
        it
            ( "prints the same next, show, tasks and resume of "
                <> name
                <> " with every projection table and view dropped; the next open brings them back"
            )
            $ \repo -> do
                setUp bin repo
                let deciding =
                        traverse
                            (fmap (\ran -> (ran.code, ran.out, ran.err)) . state bin repo)
                            [["next"], ["show"], ["tasks"], ["resume"]]
                    projected' =
                        onStore repo $ \c ->
                            (,)
                                <$> projectionRows c
                                <*> ( SQLite.query_
                                        c
                                        "SELECT name, sql FROM sqlite_schema WHERE type = 'view' ORDER BY name" ::
                                        IO [(Text, Text)]
                                    )
                before <- deciding
                (rows, views) <- projected'
                onStore repo $ \c -> do
                    for_ views $ \(view, _) ->
                        SQLite.execute_ c (SQLite.Query ("DROP VIEW " <> view))
                    for_ ("projection_versions" : projectionTables) $ \table ->
                        SQLite.execute_ c (SQLite.Query ("DROP TABLE " <> table))
                after <- deciding
                rowsAfter <- projected'
                (after, rowsAfter) `shouldBe` (before, (rows, views))
                (rows, views) `shouldSatisfy` \(r, v) -> not (null r) && not (null v)

    it "loses no event of two state processes appending to one run at once" $ \repo -> do
        _ <- drive bin repo []
        before <- logLines bin repo
        let perProcess = 10
            -- Each call appends one event: a gap never moves the run.
            appending =
                replicateM_
                    perProcess
                    (void (state bin repo ["record", "gap", "--source", "harness", "a gap"]))
        bothAtOnce appending appending
        seqs <- mapMaybe (column "seq") <$> dumped bin repo
        seqs `shouldBe` map (Number . fromIntegral) [1 .. before + 2 * perProcess]

    it
        "stores every event of 24 writers queued behind a write lock held past one busy wait"
        $ \repo -> do
            _ <- drive bin repo []
            before <- logLines bin repo
            let writers = 24
                gap = state bin repo ["record", "gap", "--source", "harness", "a gap"]
            ran <- onStore repo $ \holder -> do
                SQLite.execute_ holder "BEGIN IMMEDIATE"
                let released = sleepIO heldFor >> SQLite.execute_ holder "COMMIT"
                rights <$> allAtOnce ((Left <$> released) : replicate writers (Right <$> gap))
            [r.err | r <- ran, r.code /= 0] `shouldBe` []
            seqs <- mapMaybe (column "seq") <$> dumped bin repo
            seqs `shouldBe` map (Number . fromIntegral) [1 .. before + writers]

    describe "the read side: state report and state sql" $ do
        it "prints each report of a scripted run, a fixed header first" $ \repo -> do
            transcript <- drive bin repo balancedPath
            transcript `shouldBe` balancedTranscript
            _ <-
                called
                    bin
                    repo
                    ["record", "gap", "--source", "harness", "the plan step was slow"]
            heads <-
                traverse
                    (\name -> take 1 <$> called bin repo ["report", name])
                    ["runs", "steps", "signals", "gaps", "waits"]
            heads
                `shouldBe` map
                    (pure . Text.intercalate "\t")
                    [
                        [ "run_id"
                        , "parent_run_id"
                        , "flow"
                        , "status"
                        , "created_at"
                        , "last_event_at"
                        , "session_count"
                        , "event_count"
                        , "span_count"
                        , "input_tokens"
                        , "output_tokens"
                        , "open_gap_count"
                        , "signal_count"
                        ]
                    ,
                        [ "run_id"
                        , "step_visit_id"
                        , "step"
                        , "entered_at"
                        , "left_at"
                        , "duration_seconds"
                        , "agent_seconds"
                        ]
                    , ["run_id", "seq", "time", "session_id", "signal", "code", "detail"]
                    ,
                        [ "gap"
                        , "source"
                        , "kind"
                        , "severity"
                        , "area"
                        , "status"
                        , "fix_pr_url"
                        , "wont_fix_reason"
                        , "reporter_role"
                        , "text"
                        ]
                    ,
                        [ "run_id"
                        , "step"
                        , "visit_count"
                        , "duration_seconds"
                        , "agent_seconds"
                        , "rest_seconds"
                        ]
                    ]
            gaps <-
                called bin repo ["report", "gaps", "--since", "2000-01-01T00:00:00+01:00"]
            map (take 5 . reverse . Text.splitOn "\t") (drop 1 gaps)
                `shouldBe` [["the plan step was slow", "engineer", "\\N", "\\N", "open"]]
            runs <- called bin repo ["report", "runs", "--since", "2999-01-01T00:00:00Z"]
            length runs `shouldBe` 1

        it "ranks what slowed agents, and prints the query of the first line's cases" $ \repo -> do
            _ <- drive bin repo balancedPath
            refused <- replicateM 2 (state bin repo ["record", "await_ci.green"])
            map (.code) refused `shouldBe` [2, 2]
            _ <-
                called
                    bin
                    repo
                    ["record", "gap", "--source", "harness", "the plan step was slow"]

            report <- called bin repo ["report", "friction"]
            cases <-
                for (mapMaybe sqlLoaded report) $ \query ->
                    called bin repo ["sql", Text.unpack query]

            take 1 report `shouldBe` ["0 requests with no listener row"]
            let ranked = rowsUnder "runs\ttimes" (Text.unlines report)
            map (map (drop 3 . Text.splitOn "\t") . drop 1) cases
                `shouldBe` [replicate 2 (drop 5 row) | row <- take 1 ranked]
            map (take 2) (take 1 ranked) `shouldBe` [["1", "2"]]
            Text.unlines report
                `shouldSatisfy` Text.isInfixOf "\tslowdown\tthe plan step was slow\n"

        it "reports what a lead decided, and prints it as the block of its PR" $ \repo -> do
            originNamed repo "alpha"
            run <- startedRun bin repo
            _ <-
                called bin repo ["record", "decision", "Kept SQLite\nfor now", "--important"]
            table <- called bin repo ["report", "decisions"]
            block <-
                called bin repo ["report", "decisions", "--run", Text.unpack run, "--pr"]
            let cells = map (Text.splitOn "\t") table
            [ (who, important, words')
              | [_, _, _, _, who, important, _, _, words'] <- cells
              ]
                `shouldBe` [("who", "important", "words"), ("lead", "1", "Kept SQLite\\nfor now")]
            listItems (Text.unlines block)
                `shouldBe` ["- **IMPORTANT: Kept SQLite for now \x200B**"]

        it "names the step a worker's hand-back ended beside the decision it told" $ \repo -> do
            _ <- drive bin repo [Override "simplify_plan"]
            _ <- pipedBack bin repo ["simplify-plan"] "READY\nDecided: kept SQLite\n"
            here <-
                called bin repo ["sql", "SELECT step FROM v_steps WHERE left_at IS NULL"]
            told <- called bin repo ["sql", "SELECT who, step FROM v_decisions"]
            (here, told)
                `shouldBe` (["step", "generalize_plan"], ["who\tstep", "simplify-plan\tsimplify_plan"])

        it "refuses the block of a run the store does not hold" $ \repo -> do
            _ <- startedRun bin repo
            refused <- state bin repo ["report", "decisions", "--run", "feedc0de", "--pr"]
            (refused.code, refused.out, take 1 refused.err)
                `shouldBe` (2, [], ["state report: run feedc0de - no such run in the run store"])

        it
            "reports a run's tree by --run: its gaps and its child's, each with the source the newest event names"
            $ \repo -> do
                parent <- flowRun bin repo "architect"
                w1 <- worktree repo "w1"
                child <- directChild bin w1 parent "n1"
                _ <-
                    called bin repo ["record", "gap", "--source", "setup", "no", "ci", "cache"]
                _ <-
                    called bin w1 ["record", "gap", "--source", "harness", "a", "flaky", "test"]
                childGap <- onlyGapOf bin repo child
                -- From the parent's worktree: the correction lands in the gap's own run.
                _ <- called bin repo ["gap", "source", Text.unpack childGap, "code"]
                tree <- called bin repo ["report", "gaps", "--run", Text.unpack parent]
                runs <- called bin repo ["report", "runs", "--run", Text.unpack parent]
                alone <- called bin repo ["report", "runs", "--run", Text.unpack child]
                ( sort
                        [ (source, text)
                        | _ : source : rest <- map (Text.splitOn "\t") (drop 1 tree)
                        , text <- take 1 (reverse rest)
                        ]
                    , sort (map firstCell (drop 1 runs))
                    , map firstCell (drop 1 alone)
                    )
                    `shouldBe` ( [("code", "a flaky test"), ("setup", "no ci cache")]
                               , sort [parent, child]
                               , [child]
                               )

        it
            "reports by --repo only the gaps of that repo's runs, in any case, as TSV and as the versioned JSON"
            $ \repo -> do
                let origin name =
                        git
                            repo
                            [ "config"
                            , "remote.origin.url"
                            , "https://github.com/Ivy-Apps/" <> name <> ".git"
                            ]
                origin "alpha"
                alpha <- startedRun bin repo
                _ <-
                    called
                        bin
                        repo
                        ["record", "gap", "--source", "code", "alpha", "builds", "slowly"]
                -- Worktrees share the config: the second run's start reads the new origin.
                w1 <- worktree repo "w1"
                origin "beta"
                beta <- startedIn bin w1 ["--notes", repo.root </> "w1-notes"]
                _ <-
                    called
                        bin
                        w1
                        ["record", "gap", "--source", "setup", "beta", "has", "no", "cache"]
                betaGap <- onlyGapOf bin repo beta
                tsv <- called bin repo ["report", "gaps", "--repo", "ivy-apps/ALPHA"]
                json <-
                    called bin repo ["report", "gaps", "--json", "--repo", "Ivy-Apps/beta"]
                none <- called bin repo ["report", "gaps", "--repo", "Ivy-Apps/gamma"]
                bad <- state bin repo ["report", "gaps", "--repo", "not-a-repo"]
                ( map (Text.takeWhile (/= ':')) (drop 1 tsv)
                    , Aeson.decodeStrictText (Text.unlines json)
                    , none == take 1 tsv
                    , bad.code
                    )
                    `shouldBe` ( [alpha]
                               , Just
                                    ( object
                                        [ "version" .= (1 :: Int)
                                        , "gaps"
                                            .= [ object
                                                    [ "ref" .= betaGap
                                                    , "run" .= beta
                                                    , "repo" .= ("Ivy-Apps/beta" :: Text)
                                                    , "kind" .= ("other" :: Text)
                                                    , "source" .= ("setup" :: Text)
                                                    , "severity" .= ("slowdown" :: Text)
                                                    , "status" .= ("open" :: Text)
                                                    , "root" .= betaGap
                                                    , "text" .= ("beta has no cache" :: Text)
                                                    ]
                                               ]
                                        ]
                                    )
                               , True
                               , 2
                               )

        it
            "reports the gaps of a run the flow's graph refuses, rebuilt, and takes a gap's fix and source on it"
            $ \repo -> do
                _ <- startedRun bin repo
                old <-
                    Text.readFile "golden/replay/engineer-finished-before-derisk-gaps.jsonl"
                onStore repo $ \c -> do
                    SQLite.execute_
                        c
                        "INSERT INTO runs (id, flow, notes_dir, created_at) VALUES ('00010203', 'engineer', '/notes', '2026-11-13T00:00:00.000Z')"
                    -- Rebuild every projection from the log, as a newer kernel's first read does.
                    SQLite.execute_ c "DELETE FROM projection_versions"
                for_ (Text.lines old) $ \line -> case Aeson.decodeStrictText line of
                    Just row
                        | Just (Number n) <- field "seq" row
                        , Just (String kind) <- field "type" row
                        , Just payload <- field "data" row ->
                            appendByHand
                                (storeOf repo)
                                "00010203"
                                (truncate n)
                                (OlderEvent 1 kind (jsonText payload))
                    _ -> expectationFailure ("not a dump line: " <> show line)
                let gaps =
                        sort . mapMaybe (columns . Text.splitOn "\t") . drop 1
                            <$> called bin repo ["report", "gaps", "--run", "00010203"]
                    columns = \case
                        gap : source : _ : _ : _ : status : pr : _ -> Just [gap, source, status, pr]
                        _ -> Nothing
                before <- gaps
                _ <-
                    called
                        bin
                        repo
                        ["gap", "fixed", "00010203:23", "--pr", "https://github.com/o/r/pull/2"]
                _ <- called bin repo ["gap", "source", "00010203:9", "code"]
                after <- gaps
                (before, after)
                    `shouldBe` (
                                   [ ["00010203:23", "harness", "open", "\\N"]
                                   , ["00010203:27", "code", "open", "\\N"]
                                   , ["00010203:9", "harness", "open", "\\N"]
                                   ]
                               ,
                                   [ ["00010203:23", "harness", "fixed", "https://github.com/o/r/pull/2"]
                                   , ["00010203:27", "code", "open", "\\N"]
                                   , ["00010203:9", "code", "open", "\\N"]
                                   ]
                               )

        it "prints a SELECT as TSV, the schema with its comments" $ \repo -> do
            _ <- startedRun bin repo
            called bin repo ["sql", "SELECT 'a' || char(9) || 'b' AS x, NULL AS y"]
                `shouldReturn` ["x\ty", "a\\tb\t\\N"]
            schema <-
                called bin repo ["sql", "SELECT sql FROM sqlite_schema WHERE name = 'runs'"]
            schema `shouldSatisfy` any ("-- One row per run." `Text.isInfixOf`)

        it "answers a query with a wrong column with every table's columns" $ \repo -> do
            _ <- startedRun bin repo
            held <- onStore repo relationsHeld
            let line :: Relation.Relation -> Text
                line relation =
                    relation.name <> ": " <> Text.intercalate ", " relation.columns
            unknown <- state bin repo ["sql", "SELECT nope FROM runs"]
            (unknown.code, unknown.err)
                `shouldBe` ( 2
                           , ["state sql: sql_unknown_name - no such column: nope"]
                                <> map line held
                                <> [ "fix: state sql \"SELECT * FROM v_steps LIMIT 5\"  # or any table and columns listed above"
                                   ]
                           )
            Text.length (Text.unlines unknown.err) `shouldSatisfy` (< 10000)

        it "answers a query with a syntax error with SQLite's words alone" $ \repo -> do
            _ <- startedRun bin repo
            unparsed <- state bin repo ["sql", "SELECT id FORM runs x"]
            (unparsed.code, unparsed.err)
                `shouldBe` ( 2
                           ,
                               [ "state sql: sql_error - near \"runs\": syntax error"
                               , "fix: state sql \"SELECT sql FROM sqlite_schema\"  # it prints every table and view"
                               ]
                           )

        it "refuses every write, and an ATTACH read-write leaves the log as it was" $ \repo -> do
            _ <- startedRun bin repo
            let events =
                    onStore repo $ \c ->
                        SQLite.query_ c "SELECT * FROM events ORDER BY run_id, seq" ::
                            IO [[SQLite.SQLData]]
            before <- events
            refused <-
                traverse
                    (\sql -> state bin repo ["sql", sql])
                    [ "INSERT INTO runs (id) VALUES ('x')"
                    , "UPDATE events SET data = '{}'"
                    , "DELETE FROM events"
                    , "ATTACH 'file:" <> storeOf repo <> "?mode=rw' AS w; DELETE FROM w.events"
                    , "PRAGMA query_only = 0"
                    , "VACUUM INTO '" <> repo.root <> "/copy.db'"
                    ]
            map (\ran -> (ran.code, take 1 ran.err)) refused
                `shouldBe` replicate
                    6
                    ( 2
                    ,
                        [ "state sql: sql_not_read_only - state sql runs a SELECT only: no write, ATTACH, PRAGMA or WITH RECURSIVE"
                        ]
                    )
            events `shouldReturn` before

        it
            "shows a stopgap set in state sql, drops its row once unset, and keeps both lines"
            $ \repo -> do
                run <- startedRun bin repo
                let stopgaps =
                        called bin repo ["sql", "select key, value, reason from stopgaps"]
                _ <-
                    called bin repo ["record", "stopgap", "a.b", "\"x\"", "--reason", "r"]
                stopgaps `shouldReturn` ["key\tvalue\treason", "a.b\t\"x\"\tr"]
                _ <-
                    called bin repo ["record", "stopgap", "a.b", "--unset", "--reason", "done"]
                stopgaps `shouldReturn` ["key\tvalue\treason"]
                lines' <- dumpOf bin repo run
                length (filter ("stopgap_" `Text.isInfixOf`) lines') `shouldBe` 2

        it
            "finds a note, a question and an artifact by label: in state sql, show, and the packet's load lines"
            $ \repo -> do
                run <- startedRun bin repo
                before <- length <$> dumpOf bin repo run
                let at n = run <> ":" <> Text.pack (show (before + n))
                writeFile (repo.work </> "doc.md") "v1\n"
                for_
                    [
                        [ "note"
                        , "--topic"
                        , "design"
                        , "--label"
                        , "design"
                        , "--label"
                        , "Idea"
                        , "--tier"
                        , "useful"
                        , "one"
                        , "store"
                        ]
                    , ["ask", "--kind", "Design", "--label", "design", "which", "store?"]
                    , ["artifact", "doc.md", "--kind", "plan", "--label", "code", "--tier", "core"]
                    , ["note", "--topic", "live", "--tier", "useful", "no", "label"]
                    ]
                    (called bin repo)
                noted <-
                    called
                        bin
                        repo
                        [ "sql"
                        , "select n.text from notes n join labels l on l.run_id = n.run_id and l.event_seq = n.id where l.label = 'design'"
                        ]
                shown <- called bin repo ["show"]
                packet <- called bin repo ["resume"]
                counts <-
                    traverse
                        ( \sql ->
                            subtract 1 . length <$> called bin repo ["sql", Text.unpack sql]
                        )
                        ( mapMaybe sqlLoaded
                            . takeWhile ("  load: " `Text.isPrefixOf`)
                            . drop 1
                            . dropWhile (not . ("labels: " `Text.isPrefixOf`))
                            $ packet
                        )
                ( noted
                    , takeWhile ("  " `Text.isPrefixOf`) . drop 1 . dropWhile (/= "labels:") $ shown
                    , filter ("labels: " `Text.isPrefixOf`) packet
                    , counts
                    )
                    `shouldBe` ( ["text", "one store"]
                               , ["  Idea: " <> at 1, "  code: " <> at 4, "  design: " <> at 1 <> ", " <> at 2]
                               ,
                                   [ "labels: Idea 1 (last "
                                        <> at 1
                                        <> "), code 1 (last "
                                        <> at 4
                                        <> "), design 2 (last "
                                        <> at 2
                                        <> ")"
                                   ]
                               , [1, 1, 2]
                               )

-- | @state chief check@ of this session, from this worktree.
chiefCheck :: FilePath -> Repo -> String -> IO Ran
chiefCheck bin repo session =
    state bin (exporting "STATE_SESSION" session repo) ["chief", "check"]

-- | The ref of the one gap @state report gaps@ prints for this run.
onlyGapOf :: FilePath -> Repo -> Text -> IO Text
onlyGapOf bin repo run =
    called bin repo ["report", "gaps", "--run", Text.unpack run] >>= \case
        [_, row] -> pure (firstCell row)
        other -> fail ("not one gap: " <> show other)

-- | The first column of a TSV row.
firstCell :: Text -> Text
firstCell = Text.takeWhile (/= '\t')

-- | An action on the repo's store, over a connection of its own.
onStore :: Repo -> (SQLite.Connection -> IO a) -> IO a
onStore repo = SQLite.withConnection (storeOf repo)

{- | How long the racing writers' test holds the write lock: 3 s past one
'busyWait', so every writer that starts within 3 s outwaits SQLite's own
wait, and 22 s short of the 30 s 'patience', so the queue drains in time.
-}
heldFor :: NominalDiffTime
heldFor = busyWait + 3
