{- | The read side on a real store (#552 s9): @state sql@'s guards and TSV,
and each fixed report, through the log's own interpreter on SQLite in a
temp dir. The in-memory double has no SQL.
-}
module Engine.Store.ReadSpec (spec) where

import App.Reports qualified as Reports
import App.Store.Log (Log)
import App.Store.Log qualified as Log
import Control.Monad (when)
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple qualified as SQLite
import Effectful (Eff, (:>))
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Decision (DecidedBy (Lead, Worker), Decision (..))
import Engine.Run.Stored.Event (EngineEvent (Extended, Voided, WorktreeMoved))
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Principal (
    Link (Direct),
    Parent (..),
    Principal (ByRole),
    principalShape,
 )
import Engine.Run.Stored.Weight (Weight (..))
import Engine.Store.Effects.Impl.Projection (sqlData)
import Engine.Store.Effects.Impl.Sql qualified as Sql
import Engine.Store.Effects.Log (Reader (..))
import Engine.Store.Query (
    Report (..),
    SqlRefusal (..),
    Window (..),
    parseBound,
 )
import Facts.Feedback.Api (FeedbackEvent (FedBack))
import Facts.Feedback.Data.Stored.Feedback (Sentiment (Negative))
import Facts.Gaps.Api (GapEvent (GapMoved, GapSame, Gapped))
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    GapMove (..),
    Tracked (..),
    isOpen,
 )
import Facts.Gaps.Logic.Report (Format (Tsv), ReportedGap (..))
import Facts.Gaps.Testlib.GapGen (bareGap)
import Facts.Questions.Api (QuestionEvent (Answered, Forwarded, RuledOn))
import Facts.Questions.Data.Stored.Asking (Asker (ChildRun, Itself, Subagent))
import Facts.Questions.Data.Stored.Decider (ProofSource (InstructedLine))
import Facts.Questions.Data.Stored.Question (
    Above (TheUser),
    Kind (Design, Pick, Security),
    Proposal (..),
 )
import Hedgehog (evalIO, forAll, (===))
import Numeric.Natural (Natural)
import Run.Event (
    Envelope (..),
    Event (OfEngine, OfFeedback, OfGap, OfQuestion),
    decisionEvent,
 )
import Run.Fold qualified as Fold
import Run.State (RunState (..))
import Run.Testlib.EventGen (asksWhich, provenBy)
import Run.Testlib.LogLines (lineOf, start, started)
import Run.Testlib.RunGen (g, genAccepted)
import Run.Testlib.Store.Fixtures (
    asking,
    atStore,
    balancedRun,
    cellsOf,
    column,
    contextRun,
    record,
    refusedRun,
    rowsUnder,
    writeLogs,
 )
import Shared.Stored.Field qualified as Field
import Shared.Stored.Id (EventRef (..), RunId, runIdText)
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (Chose))
import Shared.Stored.StepArtifact (Repo (..))
import Shared.Testlib.Spelled (
    absolutePath,
    oneLine,
    run,
    runId,
    titled,
    uri,
    verbatim,
 )
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "the store's read side" $ do
    describe "state sql" $ do
        it "prints the rows of a SELECT as TSV, its header first" $
            withFixture
                ( Log.sql
                    "SELECT step_visit_id, step FROM v_steps WHERE run_id = 'r7f2' AND left_at IS NULL"
                )
                `shouldReturn` Right "step_visit_id\tstep\n16\tplan\n"

        it "spells NULL, the empty text, a number and a blob as COPY text does" $
            withFixture
                (Log.sql "SELECT NULL AS n, '' AS e, '\\N' AS t, 1.5 AS r, 2 AS i, x'0aff' AS b")
                `shouldReturn` Right "n\te\tt\tr\ti\tb\n\\N\t\t\\\\N\t1.5\t2\t\\\\x0aff\n"

        it "refuses a write, an ATTACH, a PRAGMA and a recursive CTE as not read-only" $
            withFixture (traverse Log.sql writes)
                `shouldReturn` map (const (Left SqlNotReadOnly)) writes

        it "leaves the log as it was after an ATTACH read-write and a DELETE through it" $
            withSystemTempDirectory "state-read" $ \dir -> do
                seed dir
                let db = Text.pack (dir </> "state" </> "kernel-v2.db")
                    probe = "ATTACH 'file:" <> db <> "?mode=rw' AS w; DELETE FROM w.events"
                before <- atStore dir (Log.rows run)
                atStore dir (traverse Log.sql [probe, "DELETE FROM main.events"])
                    `shouldReturn` [Left SqlNotReadOnly, Left SqlNotReadOnly]
                atStore dir (Log.rows run) `shouldReturn` before
                length before `shouldBe` length contextRun

        it "runs exactly one statement: none, or a second, is refused" $
            withFixture
                (traverse Log.sql ["", "  -- a comment", "SELECT 1; SELECT 2", "SELECT 1; nope"])
                `shouldReturn` replicate 4 (Left SqlNotOneStatement)

        it "takes one statement with a semicolon and a comment after it" $
            withFixture (Log.sql "SELECT 1 AS one; -- done") `shouldReturn` Right "one\n1\n"

        it "tells SQLite's error for a statement it cannot run" $
            withFixture (Log.sql "SELECT nope FROM runs")
                `shouldReturn` Left (SqlError "no such column: nope")

        it "prints the column comments of the schema" $
            withFixture (Log.sql "SELECT sql FROM sqlite_schema WHERE name = 'runs'")
                >>= (`shouldSatisfy` either (const False) ("-- One row per run." `Text.isInfixOf`))

    describe "state report" $ do
        it "runs: one row per run, its counts over the log and the projections" $
            withFixture (cellsOf <$> Log.report RunsReport everything)
                >>= ( `shouldBe`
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
                            [ "g1ap"
                            , "\\N"
                            , "engineer"
                            , "active"
                            , at 1
                            , at 6
                            , "0"
                            , "6"
                            , "0"
                            , "\\N"
                            , "\\N"
                            , "1"
                            , "0"
                            ]
                        ,
                            [ "r7f2"
                            , "\\N"
                            , "engineer"
                            , "stopped"
                            , at 1
                            , at 20
                            , "1"
                            , "20"
                            , "2"
                            , "\\N"
                            , "\\N"
                            , "0"
                            , "2"
                            ]
                        ]
                    )

        it
            "runs: signal_count counts a refused hand-back, a refused spawn and an agent error"
            $ withSystemTempDirectory "state-read"
            $ \dir ->
                atStore
                    dir
                    ( writeLogs [refusedRun run]
                        >> column "signal_count" <$> Log.report RunsReport everything
                    )
                    `shouldReturn` ["3"]

        it "steps and signals: the columns of v_steps and v_signals, one run's" $
            withFixture
                ( (,) . headOf
                    <$> Log.report StepsReport (Window Nothing (Just gapRunId))
                    <*> (cellsOf <$> Log.report SignalsReport (Window Nothing (Just run)))
                )
                `shouldReturn` (
                                   [ "run_id"
                                   , "step_visit_id"
                                   , "step"
                                   , "entered_at"
                                   , "left_at"
                                   , "duration_seconds"
                                   , "agent_seconds"
                                   ]
                               ,
                                   [ ["run_id", "seq", "time", "session_id", "signal", "code", "detail"]
                                   , ["r7f2", "16", at 16, "\\N", "overridden", "plan", "the research is in"]
                                   , ["r7f2", "17", at 17, "\\N", "stop", "blocked", "out of options"]
                                   ]
                               )

        it
            "friction: ranks the window's signals by runs hit, each with its newest detail"
            $ withSystemTempDirectory "state-read"
            $ \dir ->
                atStore
                    dir
                    ( writeLogs
                        [ gapRun
                        , refusedRun run
                        , refusedRun rootRunId
                        , balancedRun
                            memberRunId
                            start
                            (map (OfEngine . Extended) ["before the window", "older", "newest"])
                        ]
                        >> rowsUnder "runs\ttimes"
                            <$> Log.frictionReport
                                (lineOf run 60 started).ts
                                (Just (lineOf run 4 started).ts)
                    )
                    `shouldReturn` [
                                       [ "2"
                                       , "2"
                                       , at 5
                                       , "agent_error"
                                       , "rate_limited"
                                       , "You've hit your limit"
                                       ]
                                   , ["2", "2", at 4, "spawn_refused", "draining", "\\N"]
                                   , ["1", "2", at 5, "extend", "\\N", "newest"]
                                   ]

        it "friction: leaves a gap from before the window out of the clusters" $
            withSystemTempDirectory "state-read" $
                \dir ->
                    atStore
                        dir
                        ( writeLogs
                            [ balancedRun
                                memberRunId
                                start
                                [ OfGap (Gapped (bareGap "before the window"))
                                , OfGap (Gapped (bareGap "inside"))
                                ]
                            ]
                            >> rowsUnder "runs\tgaps"
                                <$> Log.frictionReport
                                    (lineOf run 60 started).ts
                                    (Just (lineOf run 4 started).ts)
                        )
                        `shouldReturn` [["1", "1", "m3mb:4", "slowdown", "inside"]]

        it "gaps: each gap as <run>:<seq>, where its fix stands" $
            withFixture (cellsOf <$> gapsTsv everything)
                `shouldReturn` [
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
                                   [ "g1ap:3"
                                   , "harness"
                                   , "other"
                                   , "slowdown"
                                   , "plan"
                                   , "open"
                                   , "\\N"
                                   , "\\N"
                                   , "engineer"
                                   , "slow"
                                   ]
                               ,
                                   [ "g1ap:4"
                                   , "harness"
                                   , "other"
                                   , "slowdown"
                                   , "plan"
                                   , "wont_fix"
                                   , "\\N"
                                   , "not now"
                                   , "engineer"
                                   , "done"
                                   ]
                               ]

        it
            "gaps: a linked gap shows its root's status and fix, the root in a run the filter leaves out"
            $ withLinked
                (cellsOf <$> gapsTsv (Window Nothing (Just memberRunId)))
                `shouldReturn` [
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
                               , linkedRow "m3mb:3" "fixed" fixUrl "dup"
                               , -- A chain: linked to m3mb:3, which links to the root.
                                 linkedRow "m3mb:4" "fixed" fixUrl "dup of dup"
                               , linkedRow "m3mb:5" "open" "\\N" "own"
                               ]

        it
            "gaps: each gap carries its run's repo, none for a run started outside a GitHub clone"
            $ withLinked (map (\gap -> (gap.ref, gap.repo)) <$> Log.reportedGaps everything)
                `shouldReturn` [ (EventRef memberRunId 3, Nothing)
                               , (EventRef memberRunId 4, Nothing)
                               , (EventRef memberRunId 5, Nothing)
                               , (EventRef rootRunId 3, Just rootRepo)
                               ]

        it "runs: a linked gap is not one of its run's open gaps" $
            withLinked (column "open_gap_count" <$> Log.report RunsReport everything)
                `shouldReturn` ["1", "0"]

        it "feedback: each feedback as <run>:<seq>, where the run stood, and the words" $
            withFixture (cellsOf <$> Log.report FeedbackReport everything)
                `shouldReturn` [
                                   [ "feedback"
                                   , "time"
                                   , "flow"
                                   , "step"
                                   , "task_id"
                                   , "pr_url"
                                   , "head_branch"
                                   , "head_sha"
                                   , "sentiment"
                                   , "text"
                                   ]
                               ,
                                   [ "g1ap:6"
                                   , timeOf 6
                                   , "engineer"
                                   , "gather"
                                   , "\\N"
                                   , "\\N"
                                   , "\\N"
                                   , "\\N"
                                   , "negative"
                                   , "too slow"
                                   ]
                               ]

        it "waits: per run and step, its visits, time, agent time and rest" $
            withFixture (cellsOf <$> Log.report WaitsReport (Window Nothing (Just run)))
                `shouldReturn` [
                                   [ "run_id"
                                   , "step"
                                   , "visit_count"
                                   , "duration_seconds"
                                   , "agent_seconds"
                                   , "rest_seconds"
                                   ]
                               , ["r7f2", "fuel", "1", "1.0", "0", "1.0"]
                               , -- Two spans of 4s overlap in 5s: the agent time sums them, the rest does not.
                                 ["r7f2", "gather", "1", "14.0", "8.0", "9.0"]
                               , ["r7f2", "plan", "1", "\\N", "\\N", "\\N"]
                               ]

        it "keeps rows at or after --since, by each row's own time" $
            withFixture
                ( traverse
                    ( \t ->
                        length . cellsOf <$> Log.report SignalsReport (Window (parseBound t) Nothing)
                    )
                    [timeOf 17, timeOf 18]
                )
                `shouldReturn` [2, 1]

    describe "state report decisions" $ do
        it "lists the run's decisions and those of every run below it, important first" $
            withDecisions (decisionsIn (Window Nothing (Just leadId)))
                `shouldReturn` [ ["1", "a1", "4", "Kept it"]
                               , ["0", "a1", "3", "One table"]
                               , ["0", "b1", "3", "Foreign words"]
                               , ["0", "c1", "4", "Moved words"]
                               , ["0", "e1", "4", "Elsewhere - so. Cost: none"]
                               , ["0", "f1", "4", "Secret - so. Cost: none"]
                               , ["0", "m1", "4", "Between words"]
                               , ["0", "f1", "5", "Lost - so. Cost: none"]
                               , ["0", "w1", "5", "Undone words"]
                               , ["0", "f1", "6", "Own words"]
                               , ["0", "a1", "7", "v1"]
                               ]

        it "lists every run's at or after --since" $
            withDecisions (decisionsIn (Window (parseBound (timeOf 6)) Nothing))
                `shouldReturn` [["0", "f1", "6", "Own words"], ["0", "a1", "7", "v1"]]

        it "lists lines logged at one time by run, then in log order" $
            withSystemTempDirectory "state-read" $ \dir ->
                atStore
                    dir
                    ( writeLogs
                        [ atOnce
                            ( balancedRun
                                (runId name)
                                start
                                [leadDecided Routine "x", leadDecided Routine "y"]
                            )
                        | name <- ["b1", "a1"]
                        ]
                        >> decisionsIn everything
                    )
                    `shouldReturn` [ ["0", name, seq', words']
                                   | name <- ["a1", "b1"]
                                   , (seq', words') <- [("3", "x"), ("4", "y")]
                                   ]

        it "--pr shows only the words of the run's own repo, and counts the others" $ do
            printed <- withDecisions (Log.decisionsBlock leadId)
            itemsIn printed
                `shouldBe` [ "- **IMPORTANT: Kept it \x200B**"
                           , "- Decided: One table \x200B"
                           , "- Decided: Own words \x200B"
                           , "- Decided: v1 \x200B"
                           , "- 7 decisions are not shown here, as they concern security or another repository: see the run"
                           ]
            [ token
              | token <-
                    [ "quotetoken"
                    , "Foreign"
                    , "Moved"
                    , "Secret"
                    , "Lost"
                    , "Elsewhere"
                    , "Between"
                    , "Undone"
                    ]
              , token `Text.isInfixOf` printed
              ]
                `shouldBe` []

        it
            "--pr counts a run below that names no repo, and shows the run's own words when it names none"
            $ itemsOf
                [ balancedRun leadId start [leadDecided Routine "Lead words"]
                , below "b1" (Just rootRepo) [leadDecided Routine "Named words"]
                , below "c1" Nothing [leadDecided Routine "Nameless words"]
                ]
                `shouldReturn` [ "- Decided: Lead words \x200B"
                               , "- Decided: Named words \x200B"
                               , "- 1 decision is not shown here, as it concerns security or another repository: see the run"
                               ]

        it
            "--pr counts the retry of a child in another repo, asked under the lead's own id"
            $ itemsOf
                [ balancedRun leadId (start {Event.repo = Just rootRepo}) (retryOf leadId 3 "b1")
                , below "b1" (Just otherRepo) []
                ]
                `shouldReturn` [ "- 1 decision is not shown here, as it concerns security or another repository: see the run"
                               ]

        it "--pr counts a ruling on a question whose deepest child is in another repo" $
            itemsOf (relayedOver otherRepo)
                `shouldReturn` [ "- 1 decision is not shown here, as it concerns security or another repository: see the run"
                               ]

        it
            "--pr shows a retry and a relayed ruling when every child is in the run's repo"
            $ do
                itemsOf
                    [ balancedRun leadId (start {Event.repo = Just rootRepo}) (retryOf leadId 3 "b1")
                    , below "b1" (Just rootRepo) []
                    ]
                    `shouldReturn` ["- Decided: Retry - so. Cost: none \x200B"]
                itemsOf (relayedOver rootRepo)
                    `shouldReturn` ["- Decided: Retry - so. Cost: none \x200B"]

        it
            "--pr shows what a worker told, and counts what a role that leads runs told or one not known"
            $ itemsOf
                [ balancedRun
                    leadId
                    (start {Event.repo = Just rootRepo})
                    [ decisionEvent (Decision (Worker (AgentRole role)) Routine (verbatim role))
                    | role <- tellers
                    ]
                ]
                `shouldReturn` [ "- Decided: implementer \x200B"
                               , "- 3 decisions are not shown here, as they concern security or another repository: see the run"
                               ]

        it
            "--pr shows a ruling on a worker's question, and counts one on such another role's"
            $ itemsOf
                [ balancedRun
                    leadId
                    (start {Event.repo = Just rootRepo})
                    ( concat
                        [ [asksWhich qid Pick (Subagent (AgentRole role)), rules qid role]
                        | (n, role) <- zip [3, 5 ..] tellers
                        , let qid = QId leadId n
                        ]
                    )
                ]
                `shouldReturn` [ "- Decided: implementer - so. Cost: none \x200B"
                               , "- 3 decisions are not shown here, as they concern security or another repository: see the run"
                               ]

        it "reads a run's move with what it decided after it, whenever both are logged" $ do
            trees <- traverse treeAsOneMoves [1 .. 4]
            [ (Just "o/other" `elem` map (.repo) tree.places, length tree.rows)
              | tree <- trees
              ]
                `shouldSatisfy` all (`elem` [(False, 0), (True, 1)])

    modifyMaxSuccess (const 20) $
        it "report_totals_equal_sums_over_the_projections" . hedgehog $ do
            logged <- forAll (genAccepted >>= asking)
            let final = snd (NonEmpty.last (either (error . show) id (Fold.trace g logged)))
            (runs, waits, signals, counts) <- evalIO . withSystemTempDirectory "state-read" $ \dir -> do
                atStore dir (writeLogs [logged])
                reports <-
                    atStore dir $
                        (,,)
                            <$> Log.report RunsReport everything
                            <*> Log.report WaitsReport everything
                            <*> Log.report SignalsReport everything
                counted <-
                    SQLite.withConnection (dir </> "state" </> "kernel-v2.db") $ \c ->
                        traverse
                            (fmap (\rows -> sum [n | SQLite.Only n <- rows]) . SQLite.query_ c)
                            [ "SELECT count(*) FROM events"
                            , "SELECT count(*) FROM spans"
                            , "SELECT count(*) FROM step_visits"
                            , "SELECT count(*) FROM v_signals"
                            ]
                let (r, w, s) = reports in pure (r, w, s, counted)
            let total name table = sum (map (read . Text.unpack) (column name table)) :: Int
            [ total "event_count" runs
                , total "span_count" runs
                , total "visit_count" waits
                , total "signal_count" runs
                ]
                === counts
            length (drop 1 (cellsOf signals)) === counts !! 3
            total "open_gap_count" runs
                === length [() | (_, t) <- final.gaps, isOpen t.status]
  where
    everything = Window Nothing Nothing
    writes =
        [ "INSERT INTO runs (id, flow, notes_dir, created_at) VALUES ('x', 'f', 'n', '2026-01-01T00:00:00.000Z')"
        , "UPDATE runs SET flow = 'f'"
        , "DELETE FROM events"
        , "ATTACH ':memory:' AS x"
        , "DETACH main"
        , "PRAGMA query_only = 0"
        , "SELECT * FROM pragma_table_info('runs')"
        , "VACUUM INTO '/tmp/state-read-vacuum.db'"
        , "WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c WHERE x < 3) SELECT x FROM c"
        , "CREATE TABLE t (a)"
        , "DROP VIEW v_steps"
        , "BEGIN"
        ]
    -- One worker, two roles that lead runs, and one the kernel does not name.
    tellers = ["implementer", "review-lead", "engineer", "general-purpose"]
    decisionsIn window = briefly . drop 1 . cellsOf <$> Log.decisionsReport window
    briefly rows =
        [ [weight, ofRun, seq', words']
        | [ofRun, seq', _, _, _, weight, _, _, _, words'] <- rows
        ]
    atOnce logged = fmap (\line -> line {ts = (NonEmpty.head logged).ts}) logged
    at = timeOf
    timeOf n = Field.encode Field.time (lineOf run n started).ts

{- | The items of the lead's block over these logs, the lead's first. A line may
name only a stored run and question: every run starts, then the deepest goes
on first.
-}
itemsOf :: [NonEmpty Envelope] -> IO [Text]
itemsOf logs = withSystemTempDirectory "state-read" $ \dir ->
    atStore dir $ do
        for_ logs $ \logged -> record (NonEmpty.head logged).run (NonEmpty.take 2 logged)
        for_ (reverse logs) $ \logged -> record (NonEmpty.head logged).run (NonEmpty.drop 2 logged)
        itemsIn <$> Log.decisionsBlock leadId

-- | The list items of a printed block.
itemsIn :: Text -> [Text]
itemsIn = filter ("- " `Text.isPrefixOf`) . Text.lines

-- | The store a test reads: the context run, and a run of gaps, one closed, then feedback.
withFixture :: (forall es. (Log :> es) => Eff es a) -> IO a
withFixture program = withSystemTempDirectory "state-read" $ \dir -> seed dir >> atStore dir program

seed :: FilePath -> IO ()
seed dir = atStore dir (writeLogs [contextRun, gapRun])

gapRunId :: RunId
gapRunId = runId "g1ap"

gapRun :: NonEmpty Envelope
gapRun =
    balancedRun
        gapRunId
        start
        [ OfGap (Gapped (bareGap "slow"))
        , OfGap (Gapped (bareGap "done"))
        , OfGap (GapMoved 4 (Close (WontFix (oneLine "not now"))))
        , OfFeedback (FedBack Negative (titled "too slow"))
        ]

{- | The store a linked-gap test reads: a run whose gap is fixed, and a run
of two gaps linked into its cluster and one gap of its own.
-}
withLinked :: (forall es. (Log :> es) => Eff es a) -> IO a
withLinked program =
    withSystemTempDirectory "state-read" $ \dir ->
        atStore
            dir
            ( writeLogs
                [ balancedRun
                    rootRunId
                    (start {Event.repo = Just rootRepo})
                    [ OfGap (Gapped (bareGap "root"))
                    , OfGap (GapMoved 3 (Close (Fixed (uri fixUrl))))
                    ]
                , balancedRun
                    memberRunId
                    start
                    [ OfGap (Gapped (bareGap "dup"))
                    , OfGap (Gapped (bareGap "dup of dup"))
                    , OfGap (Gapped (bareGap "own"))
                    , OfGap (GapSame 3 (EventRef rootRunId 3))
                    , OfGap (GapSame 4 (EventRef memberRunId 3))
                    ]
                ]
                >> program
            )

rootRunId, memberRunId :: RunId
rootRunId = runId "rt1"
memberRunId = runId "m3mb"

rootRepo, otherRepo :: Repo
rootRepo = Repo "Ivy-Apps" "kategory"
otherRepo = Repo "o" "other"

-- | A move to a worktree of this repo.
movedTo :: Maybe Repo -> Event
movedTo = OfEngine . WorktreeMoved (absolutePath "/w2")

{- | The decisions of the lead's tree, read while a run below it moves to
another repo and decides there, right after this many of the reader's statements.
-}
treeAsOneMoves :: Int -> IO Reports.TreeDecisions
treeAsOneMoves after = withSystemTempDirectory "state-read" $ \dir -> do
    atStore
        dir
        ( writeLogs
            [ balancedRun leadId (start {Event.repo = Just rootRepo}) []
            , below "b1" (Just rootRepo) []
            ]
        )
    ran <- newIORef 0
    Sql.readOnly (dir </> "state" </> "kernel-v2.db") $ \ro ->
        Reports.treeDecisions
            Reader
                { select = \statement params -> do
                    result <- Sql.select ro statement (map sqlData params)
                    count <- atomicModifyIORef' ran (\n -> (n + 1, n + 1))
                    when (count == after) $
                        atStore
                            dir
                            (record (runId "b1") (NonEmpty.drop 2 (below "b1" (Just rootRepo) moves)))
                    pure result
                , broken = fail
                }
            (runIdText leadId)
  where
    moves = [movedTo (Just otherRepo), leadDecided Routine "Foreign words"]

{- | A tree over two repos, and a run of its own, z1, that is not in it. The
lead a1 holds chief's proven answer. Run b1 works in another repo, and e1
rules on b1's question. c1 moved to a worktree that names no repo, m1 to
another repo and back, and w1's move to another repo is voided. f1 holds a
security ruling and one on a question it never asked, which the fold refuses.
-}
withDecisions :: (forall es. (Log :> es) => Eff es a) -> IO a
withDecisions program =
    withSystemTempDirectory "state-read" $ \dir ->
        atStore
            dir
            ( writeLogs
                [ balancedRun
                    leadId
                    (start {Event.repo = Just rootRepo})
                    [ leadDecided Routine "One table"
                    , leadDecided Important "Kept it"
                    , asksWhich answered Design Itself
                    , OfQuestion (Forwarded answered TheUser)
                    , OfQuestion
                        ( Answered
                            answered
                            (Chose "v1")
                            TheUser
                            (provenBy "quotetoken" (InstructedLine 3))
                        )
                    ]
                , below "b1" (Just otherRepo) [leadDecided Routine "Foreign words"]
                , below
                    "e1"
                    (Just rootRepo)
                    [ asksWhich (QId (runId "b1") 3) Pick (ChildRun (runId "b1"))
                    , rules (QId (runId "b1") 3) "Elsewhere"
                    ]
                , below
                    "m1"
                    (Just rootRepo)
                    [ movedTo (Just otherRepo)
                    , leadDecided Routine "Between words"
                    , movedTo (Just rootRepo)
                    ]
                , below
                    "w1"
                    (Just rootRepo)
                    [ movedTo (Just otherRepo)
                    , OfEngine (Voided 3 "an error")
                    , leadDecided Routine "Undone words"
                    ]
                , balancedRun
                    (runId "z1")
                    (start {Event.repo = Just rootRepo})
                    [leadDecided Important "Unrelated words"]
                , below
                    "c1"
                    (Just rootRepo)
                    [ movedTo Nothing
                    , leadDecided Routine "Moved words"
                    ]
                , below
                    "f1"
                    (Just rootRepo)
                    [ asksWhich (QId (runId "f1") 3) Security Itself
                    , rules (QId (runId "f1") 3) "Secret"
                    , rules (QId (runId "f1") 99) "Lost"
                    , leadDecided Routine "Own words"
                    ]
                ]
                >> program
            )
  where
    answered = QId leadId 5

{- | The lead rules on a question that its child b1 put to it, and that b1
asked under its own id for its child b2, which works in this repo. Only b1's
log names b2.
-}
relayedOver :: Repo -> [NonEmpty Envelope]
relayedOver deepest =
    [ balancedRun
        leadId
        (start {Event.repo = Just rootRepo})
        (retryOf (runId "b1") 3 "b1")
    , below
        "b1"
        (Just rootRepo)
        [asksWhich (QId (runId "b1") 3) Pick (ChildRun (runId "b2"))]
    , under (runId "b1") "b2" (Just deepest) []
    ]

-- | A question under this run's id, asked for this child, and the ruling on it.
retryOf :: RunId -> Natural -> Text -> [Event]
retryOf asker n child =
    [asksWhich qid Pick (ChildRun (runId child)), rules qid "Retry"]
  where
    qid = QId asker n

rules :: QId -> Text -> Event
rules qid answer =
    OfQuestion
        ( RuledOn
            qid
            (Proposal (oneLine answer) (oneLine "so") (oneLine "none") Nothing Routine)
        )

-- | The log of a run under the lead that started in this repo.
below :: Text -> Maybe Repo -> [Event] -> NonEmpty Envelope
below = under leadId

-- | The log of a run under this parent that started in this repo.
under :: RunId -> Text -> Maybe Repo -> [Event] -> NonEmpty Envelope
under parent name repo =
    balancedRun
        (runId name)
        start
            { Event.repo = repo
            , Event.principal =
                ByRole (Parent parent Direct) (principalShape start.principal) minBound
            }

leadId :: RunId
leadId = runId "a1"

leadDecided :: Weight -> Text -> Event
leadDecided weight = decisionEvent . Decision Lead weight . verbatim

-- | The gaps report as @state report gaps@ prints it with no flag.
gapsTsv :: (Log :> es) => Window -> Eff es Text
gapsTsv window = Log.gapsReport window Nothing Tsv

fixUrl :: Text
fixUrl = "https://github.com/o/n/pull/1"

-- | A report row of a gap 'bareGap' logged, at this status and fix.
linkedRow :: Text -> Text -> Text -> Text -> [Text]
linkedRow gap status pr text =
    [ gap
    , "harness"
    , "other"
    , "slowdown"
    , "plan"
    , status
    , pr
    , "\\N"
    , "engineer"
    , text
    ]

headOf :: Text -> [Text]
headOf = concat . take 1 . cellsOf
