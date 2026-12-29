{- | Run logs in memory: "App.Effects.Log"'s own mapping of each operation
('overRows') over the store's rows in memory
("Engine.Store.Testlib.Doubles.Log"), so they fail and read as the real ones
do. What the store reads by SQL is folded here from those rows, or throws.
-}
module App.Testlib.Doubles.Log (runLogInMemory, interceptingLog) where

import App.Effects.Log (Log (..), openRootRead, overRows, projected)
import App.Reports (StoredOpen (..))
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.List (minimumBy, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, interpret, passthrough)
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, get)
import Engine.Run.Stored.Span (Usage (..))
import Engine.Store.Projection (Projections (..))
import Engine.Store.Table (Insert (..), Value (SqlInteger, SqlText))
import Engine.Store.Testlib.Doubles.Log (Runs, keptOf, rowsOf)
import Engine.Store.Testlib.Doubles.Log qualified as Rows
import Engine.Store.Upcast (Upcasts)
import Facts.Gaps.Api qualified as Gaps
import Shared.Stored.Id (SpanId (..), runIdText)

runLogInMemory :: (State Runs :> es) => Upcasts -> Eff (Log : es) a -> Eff es a
runLogInMemory upcasts = interpret $ \_ -> \case
    SpanTotals run -> totalsIn upcasts (runIdText run) <$> get
    OpenGaps ->
        get
            >>= either (throwIO . userError) pure
                . traverse openRootRead
                . openIn upcasts
    -- SQLite computes these: their specs run the real store (#552), never this double.
    Report _ _ -> noReports
    ReportedGaps _ -> noReports
    ReportUsage {} -> noReports
    ReportFriction {} -> noReports
    ReportDecisions _ -> noReports
    PrDecisions _ -> noReports
    Search _ ->
        throwIO (userError "the in-memory store has no SQL: a search runs on SQLite")
    Sql _ ->
        throwIO (userError "the in-memory store has no SQL: state sql runs on SQLite")
    -- The rest map as in the store, each named, so a new one says here whether it reads by SQL.
    op@Exists {} -> asInStore upcasts op
    op@FirstEvent {} -> asInStore upcasts op
    op@LineAt {} -> asInStore upcasts op
    op@Rows {} -> asInStore upcasts op
    op@ReadUntil {} -> asInStore upcasts op
    op@Locked {} -> asInStore upcasts op
    op@LockedAt {} -> asInStore upcasts op
    op@ReadBlob {} -> asInStore upcasts op
    op@AppendUsage {} -> asInStore upcasts op
    op@Open -> asInStore upcasts op
    op@Children {} -> asInStore upcasts op
    op@Roots -> asInStore upcasts op
    op@LastPosition -> asInStore upcasts op
    op@RootsMovedSince {} -> asInStore upcasts op
    op@ActiveRoots -> asInStore upcasts op
    op@InNotes {} -> asInStore upcasts op
    op@ActiveAt {} -> asInStore upcasts op
    op@LastAt {} -> asInStore upcasts op
    op@PlaceOf {} -> asInStore upcasts op
    op@LatestReviewOf {} -> asInStore upcasts op
    op@OfSession {} -> asInStore upcasts op

-- | A report asked of the store in memory.
noReports :: Eff es a
noReports = throwIO (userError "the in-memory store has no SQL: reports run on SQLite")

-- | An operation as the store maps it, over the rows in memory.
asInStore :: (State Runs :> es) => Upcasts -> Log m a -> Eff es a
asInStore upcasts = Rows.runLogInMemory (projected upcasts) . overRows upcasts

{- | Every open gap of every run, as the store's @gaps@ rows hold it, joined
to its run's @run_states@ repository: both folded from the run's rows, as
the store's projections are, so a run with a row it cannot read has none.
-}
openIn :: Upcasts -> Runs -> [StoredOpen]
openIn upcasts store =
    [ StoredOpen {runId, id = fromIntegral gap, source, repo, text}
    | (_, rows) <- rowsOf store
    , let inserts = (projected upcasts).refold rows
          repo =
            listToMaybe
                [ named
                | Insert {table = "run_states", values} <- inserts
                , Just named <- [textIn values "repo"]
                ]
    , Insert {table = "gaps", values} <- inserts
    , Just status <- [textIn values "status"]
    , status `elem` Gaps.openStatuses
    , Just runId <- [textIn values "run_id"]
    , Just gap <- [integerIn values "id"]
    , Just source <- [textIn values "source"]
    , Just text <- [textIn values "text"]
    ]

-- | A @spans@ row as the store holds it, folded from its run's rows: its key, agent, start and the totals its end stored.
data StoredSpan = StoredSpan
    { run :: Text
    , spanId :: SpanId
    , agent :: Maybe Text
    , startedAt :: Text
    , ended :: Usage
    }

{- | Each span of the run and its tokens, as @v_spans@ derives them: its
requests' sums, else what its end stored; its context peak the stored one.
A request is its best row, OTel's over a hook's or a plugin's, and a span's
when its agent's latest span started by the request's time is that span, in
any run, as @v_usage@ finds it.
-}
totalsIn :: Upcasts -> Text -> Runs -> Map SpanId Usage
totalsIn upcasts run store =
    Map.fromList
        [ (s.spanId, totalOf (Map.findWithDefault [] (s.run, s.spanId) claimed) s.ended)
        | s <- spans
        , s.run == run
        ]
  where
    spans = spansIn upcasts store
    claimed = claimedBy spans (bestOf (requestsIn store))

-- | The spans of every run, each folded from its run's rows.
spansIn :: Upcasts -> Runs -> [StoredSpan]
spansIn upcasts store =
    [ StoredSpan
        { run
        , spanId = SpanId (fromIntegral span')
        , agent = textIn values "harness_agent_id"
        , startedAt
        , ended =
            Usage
                (count "input_tokens")
                (count "output_tokens")
                (count "cache_read_input_tokens")
                (count "cache_write_input_tokens")
                (count "context_peak_tokens")
        }
    | (run, rows) <- rowsOf store
    , Insert {table = "spans", values} <- (projected upcasts).refold rows
    , let count = fmap fromIntegral . integerIn values
    , Just span' <- [integerIn values "id"]
    , Just startedAt <- [textIn values "started_at"]
    ]

-- | What the totals read of a @usage@ row.
data Request = Request
    { source :: Text
    , requestId :: Text
    , agentId :: Maybe Text
    , time :: Text
    , inputTokens :: Int64
    , outputTokens :: Int64
    , cacheReadInputTokens :: Int64
    , cacheWriteInputTokens :: Int64
    }

-- | The store's @usage@ rows, in the order they were stored.
requestsIn :: Runs -> [Request]
requestsIn store =
    [ Request
        { source
        , requestId
        , agentId = textIn values "agent_id"
        , time
        , inputTokens
        , outputTokens
        , cacheReadInputTokens
        , cacheWriteInputTokens
        }
    | Insert {table = "usage", values} <- keptOf store
    , Just source <- [textIn values "source"]
    , Just requestId <- [textIn values "request_id"]
    , Just time <- [textIn values "time"]
    , Just inputTokens <- [integerIn values "input_tokens"]
    , Just outputTokens <- [integerIn values "output_tokens"]
    , Just cacheReadInputTokens <- [integerIn values "cache_read_input_tokens"]
    , Just cacheWriteInputTokens <- [integerIn values "cache_write_input_tokens"]
    ]

-- | Each span's requests: those of its agent from its start to the start of that agent's next span.
claimedBy ::
    [StoredSpan] -> [Request] -> Map (Text, SpanId) [Request]
claimedBy spans requests =
    Map.fromListWith
        (flip (<>))
        [ ((latest.run, latest.spanId), [request])
        | request <- requests
        , Just agent <- [request.agentId]
        , latest : _ <- [sortOn (Down . (.startedAt)) (startedBy agent request.time)]
        ]
  where
    startedBy agent time = [s | s <- spans, s.agent == Just agent, s.startedAt <= time]

-- | The sums of a span's requests, or with none the totals its end stored; the context peak is always the stored one.
totalOf :: [Request] -> Usage -> Usage
totalOf requests ended = case requests of
    [] -> ended
    _ ->
        Usage
            (summed (.inputTokens))
            (summed (.outputTokens))
            (summed (.cacheReadInputTokens))
            (summed (.cacheWriteInputTokens))
            ended.contextPeakTokens
  where
    summed field = Just . fromIntegral . sum . map field $ requests

-- | Each request's best row: OTel's, else the first source by name.
bestOf :: [Request] -> [Request]
bestOf requests =
    [ minimumBy (comparing (\r -> (r.source /= "otel", r.source))) rows
    | rows <- Map.elems (Map.fromListWith (<>) [(r.requestId, [r]) | r <- requests])
    ]

-- | The text a row holds in this column, if any.
textIn :: NonEmpty (Text, Value) -> Text -> Maybe Text
textIn values column = case lookup column (toList values) of
    Just (SqlText text) -> Just text
    _ -> Nothing

-- | The integer a row holds in this column, if any.
integerIn :: NonEmpty (Text, Value) -> Text -> Maybe Int64
integerIn values column = case lookup column (toList values) of
    Just (SqlInteger n) -> Just n
    _ -> Nothing

{- | The logs as this handler answers: it takes each call, and the logs
below, to pass a call on to.
-}
interceptingLog ::
    (Log :> es) =>
    (forall m b. (Log m b -> Eff es b) -> Log m b -> Eff es b) ->
    Eff es a ->
    Eff es a
interceptingLog handler = interpose $ \env -> handler (passthrough env)
