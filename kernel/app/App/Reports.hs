{- | The fixed reports of @state report@ (#552 s9, D11, D12): each one
SELECT through the store's read-only 'Reader', its columns the
body's table. A filter keeps rows at or after a time, by the row's own
time, and of one run's tree. Stored times are the store's fixed-width UTC text, so
text order is time order and @col >= ?@ compares times. Rows come in run
order, then by time or id.

Only the waits report's rest time and a run's tree, by "Engine.Store.Report", and
each gap's cluster status, by "Facts.Gaps.Logic.Report", are computed outside SQL,
from rows read back here.

"App.Friction" ranks and prints the rows 'signalGroups' and 'hookOnly' read.

The open gaps @state record gap@ compares a new gap with, and the spans'
tokens @state report review@ sums, are read back here too.
-}
module App.Reports (
    Filter (..),
    runs,
    steps,
    signals,
    gaps,
    feedback,
    waits,
    usage,
    StoredTotals (..),
    spanTotals,
    StoredOpen (..),
    openGaps,
    signalGroups,
    hookOnly,
    decisions,
    TreeDecisions (..),
    treeDecisions,
    fixed,
    readBack,
) where

import App.Decisions (Decided)
import App.Friction (HookOnly, SignalGroup, newestFirst)
import Data.Aeson (FromJSON, eitherDecodeStrict)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Engine.Store.EventRow (placingTypes)
import Engine.Store.Projection (enumIn)
import Engine.Store.Reader (Reader (..), giveUp)
import Engine.Store.Report (
    SpanTime (..),
    Visit (..),
    rests,
    restsJson,
    runTree,
 )
import Engine.Store.Table (Value (..))
import Engine.Store.Tsv (Cell (..), Result (..))
import Facts.Gaps.Api (StoredGap)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)
import Shared.Json (jsonText)
import Shared.Stored.Id (RunId, runIdText)

{- | The rows a report keeps: at or after this time, as the store spells
times, and of this run's tree, the run and every run below it, each when
given.
-}
data Filter = Filter {since :: Maybe Text, run :: Maybe Text}
    deriving stock (Eq, Show)

{- | One row per run, its status from the projections and its counts over
the log and them. A gap is open when its status is one of these spellings:
the caller passes the one open-gap rule (ruling 1a136e0a:2.9). @--since@ is
by the run's last event.

A run's tokens are its requests', each in the one run @v_usage@ gives it,
so a sum over runs counts each request once: a child run's lead's count in
the child, not in the parent whose span spawned it. A span's end that
reported totals, as a log from before @v_usage@ has, counts them in its run
when no request of that span is in @v_usage@. In such a run an agent's
requests that bound no span are not counted: as a log from before
@span_bound@, that span bound no agent, and its end's totals count its
agent's requests already. A @span_ended@ now reports none.

The requests no run claims, as a lead's before its run's @state init@, are
one last row, @unattributed@: by their own time for @--since@, and none for
@--run@. It has no run's columns, only its last request's time and tokens.
-}
runs :: (Monad n) => [Text] -> Reader n -> Filter -> n Result
runs open ro window = do
    params <- bound ro window
    fixed
        ro
        [ "WITH last (run_id, last_event_at, event_count) AS ("
        , "  SELECT run_id, max(time), count(*) FROM events GROUP BY run_id),"
        , "requests AS MATERIALIZED ("
        , "  SELECT time, run_id, span_run_id, span_id, lead, input_tokens, output_tokens FROM v_usage),"
        , "tokens (run_id, input_tokens, output_tokens) AS ("
        , "  SELECT run_id, sum(input_tokens), sum(output_tokens) FROM ("
        , "    SELECT run_id, input_tokens, output_tokens FROM requests"
        , "    WHERE lead OR span_id IS NOT NULL OR NOT EXISTS ("
        , "      SELECT 1 FROM spans"
        , "      WHERE spans.run_id = requests.run_id AND spans.input_tokens IS NOT NULL)"
        , "    UNION ALL"
        , "    SELECT run_id, input_tokens, output_tokens FROM spans"
        , "    WHERE input_tokens IS NOT NULL AND NOT EXISTS ("
        , "      SELECT 1 FROM requests"
        , "      WHERE requests.span_run_id = spans.run_id AND requests.span_id = spans.id))"
        , "  GROUP BY run_id)"
        , "SELECT * FROM ("
        , "SELECT"
        , "  runs.id AS run_id,"
        , "  runs.parent_run_id,"
        , "  runs.flow,"
        , "  run_states.status,"
        , "  runs.created_at,"
        , "  last.last_event_at,"
        , "  (SELECT count(*) FROM v_sessions WHERE v_sessions.run_id = runs.id) AS session_count,"
        , "  last.event_count,"
        , "  (SELECT count(*) FROM spans WHERE spans.run_id = runs.id) AS span_count,"
        , "  tokens.input_tokens,"
        , "  tokens.output_tokens,"
        , "  (SELECT count(*) FROM gaps WHERE gaps.run_id = runs.id"
        , "     AND gaps.status IN (SELECT value FROM json_each(?3))) AS open_gap_count,"
        , "  (SELECT count(*) FROM v_signals WHERE v_signals.run_id = runs.id) AS signal_count"
        , "FROM runs"
        , "JOIN last ON last.run_id = runs.id"
        , "LEFT JOIN run_states ON run_states.run_id = runs.id"
        , "LEFT JOIN tokens ON tokens.run_id = runs.id"
        , "WHERE (?1 IS NULL OR last.last_event_at >= ?1) AND " <> inRun "runs.id"
        , "UNION ALL"
        , "SELECT 'unattributed', NULL, NULL, NULL, NULL, max(time), NULL, NULL, NULL,"
        , "  sum(input_tokens), sum(output_tokens), NULL, NULL"
        , "FROM requests"
        , "WHERE run_id IS NULL AND ?2 IS NULL AND (?1 IS NULL OR time >= ?1)"
        , "HAVING count(*) > 0)"
        , "ORDER BY run_id = 'unattributed', run_id"
        ]
        (params <> [SqlText (jsonText open)])

-- | The columns of @v_steps@, by the visit's entry.
steps :: (Monad n) => Reader n -> Filter -> n Result
steps ro window =
    bound ro window
        >>= fixed
            ro
            [ "SELECT * FROM v_steps"
            , "WHERE (?1 IS NULL OR entered_at >= ?1) AND " <> inRun "run_id"
            , "ORDER BY run_id, step_visit_id"
            ]

-- | The columns of @v_signals@, by the signal's time.
signals :: (Monad n) => Reader n -> Filter -> n Result
signals ro window =
    bound ro window
        >>= fixed
            ro
            [ "SELECT * FROM v_signals"
            , "WHERE (?1 IS NULL OR time >= ?1) AND " <> inRun "run_id"
            , "ORDER BY run_id, seq"
            ]

{- | Each gap's row, @kept@ by the time of its @gap@ line. Every gap is
read back, the filter only marking those it keeps: a kept duplicate's root,
whose status its row shows ("Facts.Gaps.Logic.Report"), may lie outside it.
-}
gaps :: (Monad n) => Reader n -> Filter -> n [StoredGap]
gaps ro window = do
    params <- bound ro window
    readBack
        ro
        [ "SELECT json_group_array(json_object("
        , "  'runId', gaps.run_id,"
        , "  'id', gaps.id,"
        , "  'kept', "
            <> flag ("(?1 IS NULL OR events.time >= ?1) AND " <> inRun "gaps.run_id")
            <> ","
        , "  'repo', run_states.repo,"
        , "  'source', gaps.source,"
        , "  'kind', gaps.kind,"
        , "  'severity', gaps.severity,"
        , "  'area', gaps.area,"
        , "  'status', gaps.status,"
        , "  'fixPrUrl', gaps.fix_pr_url,"
        , "  'wontFixReason', gaps.wont_fix_reason,"
        , "  'rootRunId', gaps.root_run_id,"
        , "  'rootSeq', gaps.root_seq,"
        , "  'reporterRole', gaps.reporter_role,"
        , "  'text', gaps.text))"
        , "FROM gaps"
        , "JOIN events ON events.run_id = gaps.run_id AND events.seq = gaps.id"
        , "LEFT JOIN run_states ON run_states.run_id = gaps.run_id"
        ]
        params

{- | One row per feedback line, named @<run_id>:<id>@, by its time: where
the run stood then, its task its spawn's when a fan-out spawned it.
-}
feedback :: (Monad n) => Reader n -> Filter -> n Result
feedback ro window =
    bound ro window
        >>= fixed
            ro
            [ "SELECT"
            , "  feedback.run_id || ':' || feedback.id AS feedback,"
            , "  events.time,"
            , "  runs.flow,"
            , "  feedback.step,"
            , "  child_runs.task_id,"
            , "  feedback.pr_url,"
            , "  feedback.head_branch,"
            , "  events.head_sha,"
            , "  feedback.sentiment,"
            , "  feedback.text"
            , "FROM feedback"
            , "JOIN events ON events.run_id = feedback.run_id AND events.seq = feedback.id"
            , "JOIN runs ON runs.id = feedback.run_id"
            , "LEFT JOIN child_runs ON child_runs.child_run_id = feedback.run_id"
            , "WHERE (?1 IS NULL OR events.time >= ?1) AND " <> inRun "feedback.run_id"
            , "ORDER BY feedback.run_id, feedback.id"
            ]

{- | One row per run and step over its visits, by their entry: how many,
their length and agent time summed (open visits count, but have neither),
and the rest time, which only the left visits have. The rest comes from
"Engine.Store.Report" over visits and spans read back as JSON, bound as JSON, so
SQLite spells its seconds as it spells the others.

It holds one rest per run and step. So the join adds no row to a group, and
its bare @rests.millis@ is the group's one value.
-}
waits :: (Monad n) => Reader n -> Filter -> n Result
waits ro window = do
    params <- bound ro window
    visits <-
        map (\(runId, step, entered, left) -> Visit {runId, step, entered, left})
            <$> readBack
                ro
                [ "SELECT json_group_array(json_array(run_id, step, "
                    <> millis "entered_at"
                    <> ", "
                    <> millis "left_at"
                    <> "))"
                , "FROM step_visits"
                , "WHERE left_at IS NOT NULL"
                , "  AND (?1 IS NULL OR entered_at >= ?1) AND " <> inRun "run_id"
                ]
                params
    spans <-
        map (\(runId, started, ended) -> SpanTime {runId, started, ended})
            <$> readBack
                ro
                [ "SELECT json_group_array(json_array(run_id, "
                    <> millis "started_at"
                    <> ", "
                    <> millis "ended_at"
                    <> "))"
                , "FROM spans"
                , "WHERE " <> inRun "run_id"
                ]
                params
    fixed
        ro
        [ "WITH rests (run_id, step, millis) AS MATERIALIZED ("
        , -- The CASTs are for speed: ->> has no affinity, so without them SQLite makes
          -- no automatic index and scans every rest for each visit.
          "  SELECT CAST(value ->> 0 AS TEXT), CAST(value ->> 1 AS TEXT), value ->> 2 FROM json_each(?3)"
        , ")"
        , "SELECT"
        , "  v_steps.run_id,"
        , "  v_steps.step,"
        , "  count(*) AS visit_count,"
        , "  sum(v_steps.duration_seconds) AS duration_seconds,"
        , "  sum(v_steps.agent_seconds) AS agent_seconds,"
        , "  rests.millis / 1000.0 AS rest_seconds"
        , "FROM v_steps"
        , "LEFT JOIN rests ON rests.run_id = v_steps.run_id AND rests.step = v_steps.step"
        , "WHERE (?1 IS NULL OR v_steps.entered_at >= ?1) AND " <> inRun "v_steps.run_id"
        , "GROUP BY v_steps.run_id, v_steps.step"
        , "ORDER BY v_steps.run_id, min(v_steps.step_visit_id)"
        ]
        (params <> [SqlText (restsJson (rests visits spans))])

{- | The tokens of @v_usage@'s requests summed per group, by these columns
in this order: one row of every request when none is named, and no row when
no request is kept. A request is kept by its time, at or after the filter's
and before this exclusive until, as the store spells times. A request no
run claims is kept unless a run is given. A cache split or a reasoning count sums the requests
that report it, NULL when none does. @estimated@ is 1 when any request of
the group is an estimate. A lead no span spawned has the role @lead@. The sums take short names, @input@ for
@input_tokens@ and so on: a report column is read by a person.
-}
usage :: (Monad n) => [Text] -> Reader n -> Filter -> Maybe Text -> n Result
usage groups ro window before = do
    params <- bound ro window
    fixed
        ro
        ( [ "SELECT"
          , foldMap (\column -> "  " <> column <> ",\n") groups
                <> "  sum(input_tokens) AS input,"
          , "  sum(cache_read_input_tokens) AS cache_read,"
          , "  sum(cache_write_input_tokens) AS cache_write,"
          , "  sum(cache_write_5m_input_tokens) AS cache_write_5m,"
          , "  sum(cache_write_1h_input_tokens) AS cache_write_1h,"
          , "  sum(output_tokens) AS output,"
          , "  sum(reasoning_output_tokens) AS reasoning,"
          , "  max(estimated) AS estimated"
          , "FROM ("
          , "  SELECT"
          , "    time, run_id, step, model, effort, input_tokens, cache_read_input_tokens,"
          , "    cache_write_input_tokens, cache_write_5m_input_tokens, cache_write_1h_input_tokens,"
          , "    output_tokens, reasoning_output_tokens, estimated,"
          , -- A lead with no span is named lead; an agent no span binds stays NULL, apart from it.
            "    coalesce(role, CASE WHEN lead THEN 'lead' END) AS role"
          , "  FROM v_usage)"
          , "WHERE (?1 IS NULL OR time >= ?1) AND (?3 IS NULL OR time < ?3) AND "
                <> inRun "run_id"
          ]
            <> case groups of
                [] -> ["HAVING count(*) > 0"]
                _ ->
                    let keys = Text.intercalate ", " groups
                     in ["GROUP BY " <> keys, "ORDER BY " <> keys]
        )
        (params <> [maybe SqlNull SqlText before])

-- | A span's tokens as @v_spans@ derives them: NULL is none known.
data StoredTotals = StoredTotals
    { spanId :: Natural
    , input :: Maybe Natural
    , output :: Maybe Natural
    , cacheRead :: Maybe Natural
    , cacheWrite :: Maybe Natural
    , contextPeak :: Maybe Natural
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON)

-- | Each span of this run, with its tokens.
spanTotals :: (Monad n) => Text -> Reader n -> n [StoredTotals]
spanTotals run ro =
    readBack
        ro
        [ "SELECT json_group_array(json_object("
        , "  'spanId', id,"
        , "  'input', total_input_tokens,"
        , "  'output', total_output_tokens,"
        , "  'cacheRead', total_cache_read_input_tokens,"
        , "  'cacheWrite', total_cache_write_input_tokens,"
        , "  'contextPeak', context_peak_tokens))"
        , "FROM v_spans"
        , "WHERE run_id = ?1"
        ]
        [SqlText run]

{- | An open gap as the store holds it, its cells as @gaps@ spells them,
and its run's repository as @run_states@ spells it, when the run named one.
-}
data StoredOpen = StoredOpen
    { runId :: Text
    , id :: Natural
    , source :: Text
    , repo :: Maybe Text
    , text :: Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON)

{- | Every gap of every run whose status is one of these spellings: the
caller passes the one open-gap rule, as to 'runs'.
-}
openGaps :: (Monad n) => [Text] -> Reader n -> n [StoredOpen]
openGaps open ro =
    readBack
        ro
        [ "SELECT json_group_array(json_object("
        , "  'runId', gaps.run_id,"
        , "  'id', gaps.id,"
        , "  'source', gaps.source,"
        , "  'repo', run_states.repo,"
        , "  'text', gaps.text))"
        , "FROM gaps"
        , "LEFT JOIN run_states ON run_states.run_id = gaps.run_id"
        , "WHERE gaps.status IN (SELECT value FROM json_each(?1))"
        ]
        [SqlText (jsonText open)]

{- | The rows of @v_signals@ at or after this time by signal and code, each
group once and in no order: "App.Friction" ranks them. The newest detail is by
the order of the cases it prints a query for.
-}
signalGroups :: (Monad n) => Reader n -> Text -> n [SignalGroup]
signalGroups ro since =
    readBack
        ro
        [ "WITH cases AS ("
        , "  SELECT run_id, signal, code, time, detail,"
        , "    row_number() OVER (PARTITION BY signal, code ORDER BY "
            <> newestFirst
            <> ") AS age"
        , "  FROM v_signals WHERE time >= ?1)"
        , "SELECT json_group_array(json_object("
        , "  'signal', signal,"
        , "  'code', code,"
        , "  'runs', runs,"
        , "  'times', times,"
        , "  'lastSeen', last_seen,"
        , "  'detail', detail))"
        , "FROM ("
        , "  SELECT signal, code, count(DISTINCT run_id) AS runs, count(*) AS times, max(time) AS last_seen,"
        , "    max(CASE age WHEN 1 THEN detail END) AS detail"
        , "  FROM cases GROUP BY signal, code)"
        ]
        [SqlText since]

{- | The requests in this span of time a hook stored and the listener did not,
if any. It reads the @usage@ table, as @v_usage@ costs ten times as much.
-}
hookOnly :: (Monad n) => Reader n -> Text -> Text -> n (Maybe HookOnly)
hookOnly ro since before =
    listToMaybe
        <$> readBack
            ro
            [ "SELECT json_group_array(json_object('requests', requests, 'newest', newest))"
            , "FROM ("
            , "  SELECT count(*) AS requests, max(time) AS newest FROM usage AS hook"
            , "  WHERE source = 'hook' AND time >= ?1 AND time < ?2 AND NOT EXISTS ("
            , "    SELECT 1 FROM usage AS otel"
            , "    WHERE otel.request_id = hook.request_id AND otel.source = 'otel')"
            , "  HAVING count(*) > 0)"
            ]
            [SqlText since, SqlText before]

-- | The columns of @v_decisions@, by its own time, in 'decisionOrder'.
decisions :: (Monad n) => Reader n -> Filter -> n Result
decisions ro window =
    bound ro window
        >>= fixed
            ro
            [ "SELECT * FROM v_decisions"
            , "WHERE (?1 IS NULL OR time >= ?1) AND " <> inRun "run_id"
            , "ORDER BY " <> decisionOrder
            ]

{- | What the block for the PR of a run is made of: the repository, or none, of
every place a run of its tree ever worked at, as the logs spell it, and the
tree's rows of 'decisions'.
-}
data TreeDecisions = TreeDecisions {places :: [Maybe Text], rows :: [Decided]}
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON)

{- | One statement reads the places and the rows, as each statement sees a
snapshot of its own. Read apart, a run that moved to another repo and decided
there in between would have the row and not the place, and its words would
print. A run that starts after the tree is read has neither.

A voided move still counts as a place: the run may have worked there. A run
whose log holds none counts as a place with no repository. The words of a
withheld row never leave the store.
-}
treeDecisions :: (Monad n) => Reader n -> RunId -> n TreeDecisions
treeDecisions ro root =
    bound ro Filter {since = Nothing, run = Just (runIdText root)}
        >>= readBack
            ro
            [ "SELECT json_object("
            , "  'places', json(("
            , "    SELECT json_group_array(placing.data ->> '$.repo') FROM json_each(?2) AS tree"
            , "    LEFT JOIN events AS placing ON placing.run_id = tree.value AND placing.type IN "
                <> enumIn placingTypes
                <> ")),"
            , "  'rows', json(("
            , "    SELECT json_group_array(json_object("
            , "      'important', " <> flag "important" <> ","
            , "      'withheld', " <> flag "withheld" <> ","
            , "      'words', CASE WHEN withheld THEN NULL ELSE words END)"
            , "      ORDER BY " <> decisionOrder <> ")"
            , "    FROM v_decisions"
            , "    WHERE " <> inRun "run_id" <> ")))"
            ]

-- | Important first, then as they were logged. It is total, so two prints are equal.
decisionOrder :: Text
decisionOrder = "important DESC, time, run_id, seq"

{- | A value read back for Haskell, most often a list of rows: the statement
selects it as one JSON cell, which decodes to it. A statement or JSON the code
does not match is a bug.
-}
readBack :: (Monad n, FromJSON a) => Reader n -> [Text] -> [Value] -> n a
readBack ro statement params =
    fixed ro statement params >>= \case
        Result _ [[Text json]] ->
            either
                (giveUp ro . ("a report's read-back: " <>))
                pure
                (eitherDecodeStrict (encodeUtf8 json))
        result ->
            giveUp
                ro
                ("a report's read-back is not one JSON cell: " <> show result)

-- | A condition as a JSON @true@ or @false@, which SQLite spells 1 or 0. NULL is @false@.
flag :: Text -> Text
flag condition = "json(CASE WHEN " <> condition <> " THEN 'true' ELSE 'false' END)"

-- | A stored time as milliseconds since the epoch, rounded.
millis :: Text -> Text
millis column = "CAST(round(unixepoch(" <> column <> ", 'subsec') * 1000) AS INTEGER)"

{- | The filter's parameters: @?1@ the time, @?2@ the run's tree as a JSON
array of run ids ('runTree'), each NULL when not given.
-}
bound :: (Monad n) => Reader n -> Filter -> n [Value]
bound ro window = do
    tree <- traverse treeOf window.run
    pure
        [maybe SqlNull SqlText window.since, maybe SqlNull (SqlText . jsonText) tree]
  where
    treeOf run =
        runTree run
            <$> readBack
                ro
                ["SELECT json_group_array(json_array(id, parent_run_id)) FROM runs"]
                []

-- | The filter's run condition on this column: any row when no run is given, else a row of the run's tree.
inRun :: Text -> Text
inRun column = "(?2 IS NULL OR " <> column <> " IN (SELECT value FROM json_each(?2)))"

-- | A statement of the kernel's own: fixed text, so a guard refusing it is a bug.
fixed :: (Monad n) => Reader n -> [Text] -> [Value] -> n Result
fixed ro statement params =
    ro.select (Text.unlines statement) params
        >>= either (giveUp ro . ("the kernel's own SQL was refused: " <>) . show) pure
