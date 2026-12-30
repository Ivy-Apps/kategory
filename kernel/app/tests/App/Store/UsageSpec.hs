{- | @v_usage@: each request's best usage row, and the run it belongs to; the
usage report over it, and the span and run totals derived from it.
-}
module App.Store.UsageSpec (spec) where

import App.Effects.Log (Log)
import App.Effects.Log qualified as Log
import App.Testlib.Doubles.Log (runLogInMemory)
import App.Testlib.Store (atStore, cellsOf, column, record, writeLogs)
import Data.Either (isRight)
import Data.Foldable (traverse_)
import Data.List (nub, sort, unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Effectful (Eff, runPureEff, (:>))
import Effectful.State.Static.Local (evalState)
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Stored.Event (
    EngineEvent (Extended, Overridden, SessionStarted, SpanEnded, Started),
    Start (..),
 )
import Engine.Run.Stored.Event qualified as Event (Session (..))
import Engine.Run.Stored.Principal (Link (Direct), Parent (..), Principal (..))
import Engine.Run.Stored.Span qualified as Event (
    Harness (..),
    Response (..),
    Usage (..),
    noTokens,
 )
import Engine.Store.Query (
    Bounds (..),
    Group (ByEffort, ByStep),
    Report (RunsReport),
    Window (..),
 )
import Engine.Store.Query qualified as Query
import Engine.Store.Testlib.Doubles.Log (noRuns)
import Engine.Store.Upcast (shipped)
import Facts.Usage.Api (Raw (..), Source (..), parseUsageRow)
import Facts.Usage.Testlib.UsageGen (genRaw)
import Hedgehog (Gen, assert, cover, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Run.Event (Event (OfEngine))
import Run.Event qualified as Event
import Run.Testlib.ContextRun (contextRun)
import Run.Testlib.LogLines (start)
import Shared.Stored.Id (AgentId (..), SessionId (..), SpanId (..), runIdText)
import Shared.Stored.StepArtifact (Shape (OwnPr))
import Shared.Stored.Trigger (Trigger (ByInit))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (run, runId)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "v_usage" $ do
    modifyMaxSuccess (const 30) $ do
        it "reads the same whatever order its rows were stored in" . hedgehog $ do
            rows <- forAll genRequests
            shuffled <- forAll (Gen.shuffle rows)
            inOrder <- evalIO (viewOf rows)
            reordered <- evalIO (viewOf shuffled)
            inOrder === reordered

        it "reads the same after rows are sent again" . hedgehog $ do
            rows <- forAll genRequests
            again <- forAll (Gen.subsequence rows)
            once <- evalIO (viewOf rows)
            twice <- evalIO (viewOf (rows <> again))
            once === twice

        it
            "keeps a request's OTel row over a hook's or a plugin's, stored before or after"
            . hedgehog
            $ do
                rows <- forAll genRequests
                view <- evalIO (viewOf rows)
                let otel = [raw.requestId | raw@Raw {source = Otel _} <- rows]
                    kept = zip (column "request_id" view) (column "source" view)
                zip (map fst kept) (column "estimated" view)
                    === [(request, if request `elem` otel then "0" else "1") | (request, _) <- kept]
                [request | (request, "otel") <- kept] === sort (nub otel)

        it "holds one row per request" . hedgehog $ do
            rows <- forAll genRequests
            view <- evalIO (viewOf rows)
            column "request_id" view === sort (nub [raw.requestId | raw <- rows])

        it "keeps each token subset within its total" . hedgehog $ do
            rows <- forAll genRequests
            view <- evalIO (viewOf rows)
            let tokens name = map count (column name view)
                within cacheRead cacheWrite input = ((+) <$> cacheRead <*> cacheWrite) <= input
            traverse_
                assert
                ( zipWith3
                    within
                    (tokens "cache_read_input_tokens")
                    (tokens "cache_write_input_tokens")
                    (tokens "input_tokens")
                    <> zipWith
                        (\part whole -> all ((<= whole) . Just) part)
                        (tokens "reasoning_output_tokens")
                        (tokens "output_tokens")
                    <> zipWith3
                        ( \fiveMinutes oneHour whole -> all ((== whole) . Just) ((+) <$> fiveMinutes <*> oneHour)
                        )
                        (tokens "cache_write_5m_input_tokens")
                        (tokens "cache_write_1h_input_tokens")
                        (tokens "cache_write_input_tokens")
                )

    it "takes an OTel row's reasoning from the request's hook row" $ do
        view <-
            viewOf
                [lead "r1" "s1" 0 (Otel Nothing), lead "r1" "s1" 0 (Hook Nothing (Just 7))]
        map (`column` view) ["source", "reasoning_output_tokens"]
            `shouldBe` [["otel"], ["7"]]

    it
        "puts a lead's row in the latest root run its session was in by the row's time, at that run's step"
        $ withSystemTempDirectory "state-usage"
        $ \dir -> do
            atStore dir $
                traverse_
                    (\(ofRun, at, principal) -> record ofRun [begin ofRun at principal])
                    [ (first, 0, ByUser OwnPr)
                    , (second, 100, ByUser OwnPr)
                    , (child, 150, ByRole (Parent second Direct) OwnPr minBound)
                    ]
            view <-
                viewAt
                    dir
                    [ lead "before" "s1" (-10) (Hook Nothing Nothing)
                    , lead "in-first" "s1" 50 (Hook Nothing Nothing)
                    , lead "in-second" "s1" 200 (Hook Nothing Nothing)
                    , lead "other-session" "s2" 200 (Hook Nothing Nothing)
                    ]
            zip3 (column "request_id" view) (column "run_id" view) (column "step" view)
                `shouldBe` [ ("before", "\\N", "\\N")
                           , ("in-first", runIdText first, "fuel")
                           , ("in-second", runIdText second, "fuel")
                           , ("other-session", "\\N", "\\N")
                           ]

    it
        "puts a lead's row in the overlapping root run whose session's events span its time, else the latest started"
        $ withSystemTempDirectory "state-usage"
        $ \dir -> do
            -- The first run's session writes from 0 to 300, the second's from 100 to 150.
            atStore dir $
                traverse_
                    (uncurry record)
                    [
                        ( first
                        , [begin first 0 (ByUser OwnPr), line first 2 300 (OfEngine (Extended "more"))]
                        )
                    ,
                        ( second
                        ,
                            [ begin second 100 (ByUser OwnPr)
                            , line second 2 150 (OfEngine (Extended "more"))
                            ]
                        )
                    ]
            view <-
                viewAt
                    dir
                    [ lead "in-both" "s1" 120 (Hook Nothing Nothing)
                    , lead "in-first-only" "s1" 200 (Hook Nothing Nothing)
                    , lead "past-both" "s1" 400 (Hook Nothing Nothing)
                    ]
            zip (column "request_id" view) (column "run_id" view)
                `shouldBe` [ ("in-both", runIdText second)
                           , ("in-first-only", runIdText first)
                           , ("past-both", runIdText second)
                           ]

    it
        "puts an agent's row in its span's run, with the span's role and step, past the span's end"
        $ withSystemTempDirectory "state-usage"
        $ \dir -> do
            atStore dir (writeLogs [contextRun])
            view <- viewAt dir [boundAgentRow]
            map (`column` view) ["run_id", "role", "step"]
                `shouldBe` [[runIdText run], ["researcher"], ["research"]]

    it
        "puts a child run's lead's row in the child run at that run's step, with its span's role and id from the parent run"
        $ withSystemTempDirectory "state-usage"
        $ \dir -> do
            atStore dir $ do
                writeLogs [contextRun]
                record child $
                    childLedBy "a0123456789abcdef" <> [line child 3 1 (movedTo "plan")]
            view <- viewAt dir [boundAgentRow]
            map (`column` view) ["run_id", "role", "step", "span_id"]
                `shouldBe` [[runIdText child], ["researcher"], ["plan"], ["3"]]

    it
        "puts a child run's lead's row from before its state init in the child run, at the step that spawned it"
        $ withSystemTempDirectory "state-usage"
        $ \dir -> do
            atStore dir $ do
                writeLogs [contextRun]
                record child (childLedBy "a0123456789abcdef")
            view <- viewAt dir [boundAgentRow {time = addUTCTime (-10) epoch}]
            map (`column` view) ["run_id", "step"]
                `shouldBe` [[runIdText child], ["research"]]

    it
        "puts an unbound worker's row in the child run its parent agent leads, at that run's step, not in its session's root run"
        $ withSystemTempDirectory "state-usage"
        $ \dir -> do
            atStore dir $ do
                writeLogs [contextRun]
                record child $
                    childLedBy "a0123456789abcdef" <> [line child 3 1 (movedTo "plan")]
                record first [begin first 1 (ByUser OwnPr)]
            view <- viewAt dir [workerOf "a0123456789abcdef"]
            map (`column` view) ["run_id", "step"]
                `shouldBe` [[runIdText child], ["plan"]]

    it
        "puts an unbound worker's row in the run of its parent agent's span, not in its session's root run"
        $ withSystemTempDirectory "state-usage"
        $ \dir -> do
            atStore dir $ do
                writeLogs [contextRun]
                record first [begin first 1 (ByUser OwnPr)]
            view <- viewAt dir [workerOf "a0123456789abcdef"]
            column "run_id" view `shouldBe` [runIdText run]

    it
        "keeps an unbound worker's row in its session's root run when no run knows its parent agent"
        $ withSystemTempDirectory "state-usage"
        $ \dir -> do
            atStore dir $ do
                writeLogs [contextRun]
                record first [begin first 1 (ByUser OwnPr)]
            view <- viewAt dir [workerOf "a-unknown"]
            column "run_id" view `shouldBe` [runIdText first]

    it "reads the later of two steps a run moved to in one instant" $
        withSystemTempDirectory "state-usage" $ \dir -> do
            atStore dir $
                record
                    first
                    [ begin first 0 (ByUser OwnPr)
                    , line first 2 50 (movedTo "review")
                    , line first 3 50 (movedTo "plan")
                    ]
            view <- viewAt dir [lead "r1" "s1" 50 (Hook Nothing Nothing)]
            column "step" view `shouldBe` ["plan"]

    modifyMaxSuccess (const 30)
        $ it
            "gives a root lead's row the step of its run's last visit begun by the row's time"
            . hedgehog
        $ do
            gaps <- forAll (Gen.list (Range.constant 2 6) (Gen.int (Range.constant 0 2)))
            times <-
                forAll (Gen.list (Range.constant 4 8) (Gen.int (Range.constant (-3) 12)))
            -- The steps take turns: a move to the step the run is at starts no visit.
            let entered = scanl1 (+) gaps
                events =
                    begin first 0 (ByUser OwnPr)
                        : [ line first n (fromIntegral at) (movedTo step)
                          | (n, at, step) <- zip3 [2 ..] entered (cycle ["plan", "review"])
                          ]
                rows = leadsAt times
            (view, visits) <- evalIO . withSystemTempDirectory "state-usage" $ \dir -> do
                atStore dir (record first events)
                (,) <$> viewAt dir rows <*> visitsIn dir
            let begunBy at = [visit | visit@(enteredAt, _) <- visits, enteredAt <= at]
                chosen = map (unsnoc . begunBy . (.time)) rows
                laterToCome at = any ((> at) . fst) visits
                betweenVisits row = not (null (begunBy row.time)) && laterToCome row.time
                sharesInstant (earlier, (enteredAt, _)) = enteredAt `elem` map fst earlier
            cover 10 "two visits share the chosen instant" (any (any sharesInstant) chosen)
            cover 10 "before the first visit" (any (< 0) times)
            cover 10 "between two visits" (any betweenVisits rows)
            zip (column "request_id" view) (column "step" view)
                === zip (map (.requestId) rows) (map (maybe "\\N" (snd . snd)) chosen)

    describe "v_spans totals" $ do
        it "sums a span's tokens over its requests in v_usage" $
            withSystemTempDirectory "state-usage" $ \dir -> do
                atStore dir (writeLogs [contextRun])
                stored dir [boundAgentRow, boundAgentRow {requestId = "r2"}]
                spanTotals dir
                    `shouldReturn` [ ["3", "200", "40", "20", "0"]
                                   , ["4", "\\N", "\\N", "\\N", "\\N"]
                                   ]

        it "reads each span's totals of a run back for state report review" $
            withSystemTempDirectory "state-usage" $ \dir -> do
                atStore dir (writeLogs [contextRun])
                stored dir [boundAgentRow]
                atStore dir (Log.spanTotals run)
                    `shouldReturn` Map.fromList
                        [ (SpanId 3, Event.Usage (Just 100) (Just 20) (Just 10) (Just 0) Nothing)
                        , (SpanId 4, Event.noTokens)
                        ]

        modifyMaxSuccess (const 30)
            $ it "reads the same span totals from the in-memory double as from the store"
                . hedgehog
            $ do
                requests <- forAll genRequests
                late <- forAll (Gen.subsequence (nub [r.requestId | r <- requests]))
                let rows =
                        [ r
                            { agent = Just "a0123456789abcdef"
                            , parentAgent = Nothing
                            , time = if r.requestId `elem` late then boundAgentRow.time else epoch
                            }
                        | r <- requests
                        ]
                    totals :: (Log :> es) => Eff es (Map.Map SpanId Event.Usage)
                    totals = do
                        writeLogs [contextRun]
                        appendAll rows
                        Log.spanTotals run
                inStore <- evalIO . withSystemTempDirectory "state-usage" $ \dir -> atStore dir totals
                runPureEff (evalState noRuns (runLogInMemory shipped totals)) === inStore

        it "shows the totals a span's end stored when no request of it is in v_usage" $
            withSystemTempDirectory "state-usage" $ \dir -> do
                atStore dir $
                    writeLogs
                        [endedWith 4 (Event.Usage (Just 300) (Just 7) (Just 30) (Just 3) (Just 90))]
                spanTotals dir
                    `shouldReturn` [ ["3", "\\N", "\\N", "\\N", "\\N"]
                                   , ["4", "300", "7", "30", "3"]
                                   ]

        modifyMaxSuccess (const 30)
            $ it
                "shows the same totals for a span from its requests as for an old log's span that stored their sums"
                . hedgehog
            $ do
                requests <- forAll (Gen.list (Range.linear 1 5) genCounts)
                let rows =
                        [ boundAgentRow
                            { requestId = "r" <> Text.pack (show i)
                            , input
                            , cacheRead
                            , cacheWrite
                            , output
                            }
                        | (i, (input, cacheRead, cacheWrite, output)) <- zip [1 :: Int ..] requests
                        ]
                    summed f = Just (sum (map f requests))
                    oldLog =
                        endedWith 3 $
                            Event.Usage
                                (summed (\(input, _, _, _) -> input))
                                (summed (\(_, _, _, output) -> output))
                                (summed (\(_, cacheRead, _, _) -> cacheRead))
                                (summed (\(_, _, cacheWrite, _) -> cacheWrite))
                                Nothing
                new <- evalIO . withSystemTempDirectory "state-usage" $ \dir -> do
                    atStore dir (writeLogs [contextRun])
                    stored dir rows
                    spanTotals dir
                old <- evalIO . withSystemTempDirectory "state-usage" $ \dir -> do
                    atStore dir (writeLogs [oldLog])
                    spanTotals dir
                new === old

    describe "state report runs" $ do
        it
            "counts no request of a subagent no span binds beside the span totals its end reported, as a log from before span_bound"
            $ withSystemTempDirectory "state-usage"
            $ \dir -> do
                atStore
                    dir
                    ( writeLogs
                        [endedWith 4 (Event.Usage (Just 300) (Just 7) Nothing Nothing Nothing)]
                    )
                stored
                    dir
                    [ (lead "sub" "s1" 0 (Hook Nothing Nothing)) {agent = Just "a-unbound"}
                    , lead "lead" "s1" 0 (Hook Nothing Nothing)
                    ]
                runsColumns dir (Window Nothing Nothing) ["input_tokens", "output_tokens"]
                    `shouldReturn` [["400"], ["27"]]

        it
            "counts the requests of a subagent no span binds, as no span's end reports totals"
            $ withSystemTempDirectory "state-usage"
            $ \dir -> do
                atStore dir (writeLogs [contextRun])
                stored
                    dir
                    [ (lead "sub" "s1" 0 (Hook Nothing Nothing)) {agent = Just "a-unbound"}
                    , lead "lead" "s1" 0 (Hook Nothing Nothing)
                    ]
                runsColumns dir (Window Nothing Nothing) ["input_tokens", "output_tokens"]
                    `shouldReturn` [["200"], ["40"]]

        it "counts a run's tokens as its spans' totals plus its lead's requests" $
            withSystemTempDirectory "state-usage" $ \dir -> do
                atStore
                    dir
                    ( writeLogs
                        [endedWith 4 (Event.Usage (Just 300) (Just 7) Nothing Nothing Nothing)]
                    )
                stored dir [boundAgentRow, lead "lead" "s1" 0 (Hook Nothing Nothing)]
                runsColumns dir (Window Nothing Nothing) ["input_tokens", "output_tokens"]
                    `shouldReturn` [["500"], ["47"]]

        it
            "counts a child run's lead's requests in the child run only, and an old log's span totals in its run"
            $ withSystemTempDirectory "state-usage"
            $ \dir -> do
                atStore dir $ do
                    writeLogs
                        [endedWith 4 (Event.Usage (Just 300) (Just 7) Nothing Nothing Nothing)]
                    record child (childLedBy "a0123456789abcdef")
                stored dir [boundAgentRow]
                runsColumns
                    dir
                    (Window Nothing Nothing)
                    ["run_id", "input_tokens", "output_tokens"]
                    `shouldReturn` [[runIdText run, runIdText child], ["300", "100"], ["7", "20"]]

        it "shows the requests no run claims as one unattributed row, not with --run" $
            withSystemTempDirectory "state-usage" $ \dir -> do
                atStore dir (record first [begin first 0 (ByUser OwnPr)])
                stored
                    dir
                    [ lead "before-init" "s1" (-10) (Hook Nothing Nothing)
                    , lead "other-session" "s2" 50 (Hook Nothing Nothing)
                    , lead "in-first" "s1" 50 (Hook Nothing Nothing)
                    ]
                let tokensOf window =
                        runsColumns dir window ["run_id", "input_tokens", "output_tokens"]
                tokensOf (Window Nothing Nothing)
                    `shouldReturn` [[runIdText first, "unattributed"], ["100", "200"], ["20", "40"]]
                tokensOf (Window Nothing (Just first))
                    `shouldReturn` [[runIdText first], ["100"], ["20"]]

        modifyMaxSuccess (const 30)
            $ it "sums its runs' and its unattributed row's tokens to each request's once"
                . hedgehog
            $ do
                requests <-
                    forAll $
                        Gen.list
                            (Range.linear 0 8)
                            ( (,)
                                <$> Gen.element ["s1", "s2"]
                                <*> Gen.int (Range.linear (-50) 200)
                            )
                agentBound <- forAll Gen.bool
                let rows =
                        [ lead
                            ("lead-" <> Text.pack (show i))
                            session
                            (fromIntegral at)
                            (Hook Nothing Nothing)
                        | (i, (session, at)) <- zip [1 :: Int ..] requests
                        ]
                            <> [boundAgentRow | agentBound]
                inputs <- evalIO . withSystemTempDirectory "state-usage" $ \dir -> do
                    atStore dir $ do
                        writeLogs [contextRun]
                        record child (childLedBy "a0123456789abcdef")
                        record first [begin first 0 (ByUser OwnPr)]
                        record second [begin second 100 (ByUser OwnPr)]
                    -- Each request is stored twice, so a sum counting a source each would show it.
                    stored dir (rows <> [row {source = Otel Nothing} | row <- rows])
                    runsColumns dir (Window Nothing Nothing) ["input_tokens"]
                sum (foldMap (mapMaybe count) inputs) === 100 * fromIntegral (length rows)

    describe "state report friction" $ do
        let requestsLine rows =
                withSystemTempDirectory "state-usage" $ \dir -> do
                    stored dir rows
                    take 1 . Text.lines
                        <$> atStore
                            dir
                            (Log.frictionReport (addUTCTime 3600 epoch) (Just (addUTCTime 50 epoch)))
            hook = Hook Nothing Nothing

        it
            "counts the requests only a hook stored, from the window's start to 10 minutes ago"
            $ requestsLine
                [ lead "early" "s1" 49 hook
                , lead "first" "s1" 50 hook
                , lead "both" "s1" 400 hook
                , lead "both" "s1" 400 (Otel Nothing)
                , lead "last" "s2" 2999 hook
                , lead "settling" "s2" 3000 hook
                ]
                `shouldReturn` [ "2 requests with no listener row, newest at 2026-01-01T00:49:59.000Z"
                               ]

        it "counts 0 when the listener stored each request" $
            requestsLine [lead "both" "s1" 400 hook, lead "both" "s1" 400 (Otel Nothing)]
                `shouldReturn` ["0 requests with no listener row"]

    describe "state report usage" $ do
        it "counts a request no run claims, not with --run" $
            withSystemTempDirectory "state-usage" $ \dir -> do
                atStore dir (record first [begin first 0 (ByUser OwnPr)])
                stored
                    dir
                    [ lead "before-init" "s1" (-10) (Hook Nothing Nothing)
                    , lead "in-first" "s1" 50 (Hook Nothing Nothing)
                    ]
                let inputOf ofRun =
                        column "input"
                            <$> atStore dir (Log.usageReport (Bounds Nothing Nothing) ofRun [])
                inputOf Nothing `shouldReturn` ["200"]
                inputOf (Just first) `shouldReturn` ["100"]

        it "counts a child run's lead's rows in the child run's report" $
            withSystemTempDirectory "state-usage" $
                \dir -> do
                    atStore dir $ do
                        writeLogs [contextRun]
                        record child (childLedBy "a0123456789abcdef")
                    stored dir [boundAgentRow]
                    atStore
                        dir
                        (Log.usageReport (Bounds Nothing Nothing) (Just child) [Query.ByRole])
                        `shouldReturn` Text.unlines
                            [ "role\tinput\tcache_read\tcache_write\tcache_write_5m\tcache_write_1h\toutput\treasoning\testimated"
                            , "researcher\t100\t10\t0\t\\N\t\\N\t20\t\\N\t1"
                            ]

        it
            "names the lead's role lead, apart from an agent no span binds, both at their run's step"
            $ withSystemTempDirectory "state-usage"
            $ \dir -> do
                atStore dir (writeLogs [contextRun])
                stored
                    dir
                    [ boundAgentRow
                    , lead "lead" "s1" 0 (Hook Nothing Nothing)
                    , (lead "sub" "s1" 0 (Hook Nothing Nothing)) {agent = Just "a-unbound"}
                    ]
                atStore
                    dir
                    (Log.usageReport (Bounds Nothing Nothing) Nothing [Query.ByRole, ByStep])
                    `shouldReturn` Text.unlines
                        [ "role\tstep\tinput\tcache_read\tcache_write\tcache_write_5m\tcache_write_1h\toutput\treasoning\testimated"
                        , "\\N\tplan\t100\t10\t0\t\\N\t\\N\t20\t\\N\t1"
                        , "lead\tplan\t100\t10\t0\t\\N\t\\N\t20\t\\N\t1"
                        , "researcher\tresearch\t100\t10\t0\t\\N\t\\N\t20\t\\N\t1"
                        ]

        it
            "sums each group's tokens over the requests at or after --since and before --until"
            $ withSystemTempDirectory "state-usage"
            $ \dir -> do
                atStore dir (record first [begin first 0 (ByUser OwnPr)])
                stored
                    dir
                    [ lead "r1" "s1" 10 (Hook (Just "high") Nothing)
                    , lead "r2" "s1" 20 (Hook (Just "high") (Just 5))
                    , lead "r3" "s1" 30 (Otel (Just "low"))
                    , lead "no-run" "s2" 30 (Hook (Just "low") Nothing)
                    , lead "before" "s1" 9 (Hook (Just "low") Nothing)
                    , lead "at-until" "s1" 100 (Hook (Just "low") Nothing)
                    ]
                atStore dir (Log.usageReport (bounds 10 100) Nothing [ByEffort])
                    `shouldReturn` Text.unlines
                        [ "effort\tinput\tcache_read\tcache_write\tcache_write_5m\tcache_write_1h\toutput\treasoning\testimated"
                        , "high\t200\t20\t0\t\\N\t\\N\t40\t5\t1"
                        , "low\t200\t20\t0\t\\N\t\\N\t40\t\\N\t1"
                        ]

        modifyMaxSuccess (const 30)
            $ it "splits a range's sums at any time between two ranges that meet there"
                . hedgehog
            $ do
                times <- forAll (Gen.list (Range.linear 0 8) (Gen.int (Range.linear 1 100)))
                cut <- fromIntegral <$> forAll (Gen.int (Range.linear 0 101))
                let input range =
                        sum . map (read . Text.unpack) . column "input"
                            <$> Log.usageReport range Nothing []
                (whole, before, after) <- evalIO . withSystemTempDirectory "state-usage" $ \dir -> do
                    atStore dir (record first [begin first 0 (ByUser OwnPr)])
                    stored dir (leadsAt times)
                    atStore
                        dir
                        ( (,,)
                            <$> input (bounds 0 102)
                            <*> input (bounds 0 cut)
                            <*> input (bounds cut 102)
                        )
                (before + after, whole)
                    === (whole, 100 * fromIntegral (length times) :: Integer)
  where
    -- At or after this many seconds after 'epoch', and before that many.
    bounds :: NominalDiffTime -> NominalDiffTime -> Bounds
    bounds from to = Bounds (Just (addUTCTime from epoch)) (Just (addUTCTime to epoch))
    -- A request of the agent 'contextRun' binds to its first span, past that span's end.
    boundAgentRow =
        (lead "r1" "s9" 100000 (Hook Nothing Nothing))
            { agent = Just "a0123456789abcdef"
            }
    -- A request in session s1 of an agent no span binds, spawned by this agent.
    workerOf parent =
        (lead "w1" "s1" 100000 (Otel Nothing))
            { agent = Just "a-worker"
            , parentAgent = Just parent
            }
    -- 'contextRun' with this span's end reporting these tokens, as a log from before v_usage.
    endedWith n reported =
        fmap
            ( \logged -> case logged.event of
                OfEngine (SpanEnded spanId ending _ sha)
                    | spanId == SpanId n ->
                        logged
                            { Event.event =
                                OfEngine (SpanEnded spanId ending (Event.Response reported Nothing) sha)
                            }
                _ -> logged
            )
            contextRun
    first = runId "ra1"
    second = runId "rb2"
    child = runId "rc3"
    {- A child run of 'run' whose session this agent bound by @state init@:
    the child's lead, spawned by a span of 'run'.
    -}
    childLedBy agent =
        [ begin child 0 (ByRole (Parent run Direct) OwnPr minBound)
        , line child 2 0 . OfEngine . SessionStarted $
            Event.Session
                (Event.Harness "claude-code")
                Nothing
                Nothing
                (ByInit (Just (AgentId agent)))
                Nothing
        ]
    movedTo step = OfEngine (Overridden (StateName step) "moved")
    -- A run's first line, written in session s1 this many seconds after 'epoch'.
    begin ofRun at principal = line ofRun 1 at (OfEngine (Started start {principal}))
    -- A run's line at this seq, written in session s1 this many seconds after 'epoch'.
    line ofRun number at =
        Event.Envelope
            Event.Cli
            number
            (addUTCTime at epoch)
            ofRun
            Nothing
            (Just (SessionId "s1"))

{- | Requests in any order, each sent by one or two sources with the same
counts: OTel, and a hook or a plugin, never both.
-}
genRequests :: Gen [Raw]
genRequests = do
    n <- Gen.int (Range.linear 1 6)
    requests <- traverse request [1 .. n]
    Gen.shuffle (concat requests)
  where
    request :: Int -> Gen [Raw]
    request i = Gen.filter (all (isRight . parseUsageRow)) $ do
        counts <- genRaw
        let (effort, reasoning) = case counts.source of
                Otel sent -> (sent, Nothing)
                Hook sent reported -> (sent, reported)
                Plugin reported -> (Nothing, reported)
        sources <-
            Gen.element
                [ [Otel effort]
                , [Hook effort reasoning]
                , [Plugin reasoning]
                , [Otel effort, Hook effort reasoning]
                , [Otel effort, Plugin reasoning]
                ]
        pure
            [counts {requestId = "req-" <> Text.pack (show i), source} | source <- sources]

-- | One request's input, cache reads, cache writes and output: the cache within the input.
genCounts :: Gen (Natural, Natural, Natural, Natural)
genCounts = do
    cacheRead <- Gen.integral (Range.linear 0 1000)
    cacheWrite <- Gen.integral (Range.linear 0 1000)
    uncached <- Gen.integral (Range.linear 0 1000)
    output <- Gen.integral (Range.linear 0 1000)
    pure (cacheRead + cacheWrite + uncached, cacheRead, cacheWrite, output)

-- | Each span's id and v_spans' totals: input, output, cache read, cache write.
spanTotals :: FilePath -> IO [[Text]]
spanTotals dir =
    drop 1 . cellsOf
        <$> selected
            dir
            "SELECT id, total_input_tokens, total_output_tokens, total_cache_read_input_tokens, total_cache_write_input_tokens FROM v_spans ORDER BY id"

-- | Each step visit in the store, by its id: when the run moved in, and the step.
visitsIn :: FilePath -> IO [(UTCTime, Text)]
visitsIn dir = do
    visits <-
        selected dir "SELECT entered_at, step FROM v_steps ORDER BY step_visit_id"
    entered <- traverse (iso8601ParseM . Text.unpack) (column "entered_at" visits)
    pure (zip entered (column "step" visits))

-- | These columns of the runs report over this window.
runsColumns :: FilePath -> Window -> [Text] -> IO [[Text]]
runsColumns dir window names =
    (\report -> map (`column` report) names)
        <$> atStore dir (Log.report RunsReport window)

-- | Requests r1, r2 and on of session s1's lead, each this many seconds after 'epoch'.
leadsAt :: [Int] -> [Raw]
leadsAt times =
    [ lead ("r" <> tshow i) "s1" (fromIntegral at) (Hook Nothing Nothing)
    | (i, at) <- zip [1 :: Int ..] times
    ]

-- | A request of a session's lead, this many seconds after 'epoch'.
lead :: Text -> Text -> NominalDiffTime -> Source Text -> Raw
lead requestId session at source =
    Raw
        { requestId
        , session
        , agent = Nothing
        , parentAgent = Nothing
        , time = addUTCTime at epoch
        , model = "claude-opus-4-5"
        , source
        , input = 100
        , cacheRead = 10
        , cacheWrite = 0
        , cacheWrite5m = Nothing
        , cacheWrite1h = Nothing
        , output = 20
        }

epoch :: UTCTime
epoch = UTCTime (fromGregorian 2026 1 1) 0

-- | v_usage, by request, after these rows are stored one by one in a new store.
viewOf :: [Raw] -> IO Text
viewOf rows = withSystemTempDirectory "state-usage" (`viewAt` rows)

viewAt :: FilePath -> [Raw] -> IO Text
viewAt dir rows = do
    stored dir rows
    selected dir "SELECT * FROM v_usage ORDER BY request_id"

-- | What this SQL query prints over the store at this directory.
selected :: FilePath -> Text -> IO Text
selected dir query = either (error . show) id <$> atStore dir (Log.sql query)

-- | These rows stored one by one in the store at this directory.
stored :: FilePath -> [Raw] -> IO ()
stored dir rows = atStore dir (appendAll rows)

-- | These rows appended one by one.
appendAll :: (Log :> es) => [Raw] -> Eff es ()
appendAll =
    traverse_ (Log.appendUsage . (:| []) . either (error . show) id . parseUsageRow)

-- | A count's cell; NULL is none.
count :: Text -> Maybe Integer
count "\\N" = Nothing
count cell = Just (read (Text.unpack cell))
