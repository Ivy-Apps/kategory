{- | The views over the projections and the log (#552 Appendix A): the read
API an agent queries with @state sql@. Each is its @CREATE VIEW@ statement
exactly as SQLite stores it in @sqlite_schema.sql@, comments kept and no
@;@, so the open that checks the projections' DDL checks the views too, and
a changed view is made anew by the same rebuild. View text is DDL, as the
tables' beside their rows functions is, and the store only runs it.
-}
module App.Views (stepAt, views) where

import App.Views.Decisions (decisions)
import Data.Text (Text)
import Data.Text qualified as Text

-- | Every view, each after the views and tables it reads.
views :: [Text]
views =
    [ sessions
    , signals
    , steps
    , coverage
    , findings
    , reviews
    , sliceMerges
    , usage
    , spans
    , statement (decisions stepBefore)
    ]

statement :: [Text] -> Text
statement = Text.intercalate "\n"

coverage :: Text
coverage =
    statement
        [ "CREATE VIEW v_coverage AS"
        , "-- What a run's review covered: one row per file a reviewer read in a shard."
        , "SELECT"
        , "  run_id,                               -- the run"
        , "  path,                                 -- the file read"
        , "  aspect,                               -- what the reviewer looks for, as the posted review counts it"
        , "  reviewer,                             -- the reviewer: a lane such as blockers, or a group such as G1"
        , "  shard                                 -- the shard it read the file in: a shard id, or 'whole diff'"
        , "FROM files_reviewed"
        ]

findings :: Text
findings =
    statement
        [ "CREATE VIEW v_findings AS"
        , "-- The findings of a run's review, each with the lead's latest call on it."
        , "SELECT"
        , "  run_id,                               -- the run"
        , "  finding_id,                           -- <round>.<reviewer>.<n>, such as 2.blockers.1"
        , "  reviewer,                             -- the reviewer that raised it"
        , "  shard,                                -- the shard it was raised in this round: a shard id, or 'whole diff'"
        , "  posted,                               -- the latest earlier round that posted it. NULL: raised this round"
        , "  span_id,                              -- the span of the reviewer's worker that raised it, as v_spans.id."
        , "                                        -- NULL: the lead raised it from a concern, or an earlier round posted it"
        , "  path,                                 -- the file it sits in"
        , "  line,                                 -- the line on the diff's new side. NULL: the whole file"
        , "  severity,                             -- how bad the reviewer said it is"
        , "  decision,                             -- kept or dropped. NULL: untriaged"
        , "  triage_severity,                      -- how bad the lead says it is. Set only when kept"
        , "  category,                             -- the kind of problem the lead says it is. Set only when kept"
        , "  drop_reason,                          -- why the lead dropped it. Set only when dropped"
        , "  title                                 -- what is wrong, in a line"
        , "FROM findings"
        ]

{- | vcs.change.id is derived from the stored PR URL, never stored again: a
review's PR URL is @https://github.com/<owner>/<repo>/pull/<n>@ by its codec.
-}
reviews :: Text
reviews =
    statement
        [ "CREATE VIEW v_reviews AS"
        , "-- One row per review run: what it reviews, and the size of the diff its gather read."
        , "SELECT"
        , "  started.run_id,                       -- the run"
        , "  started.data ->> '$.review_pr' AS review_pr,"
        , "                                        -- the PR's URL. NULL: a review of a diff with no PR"
        , "  substr(started.data ->> '$.review_pr', instr(started.data ->> '$.review_pr', '/pull/') + 6) AS change_id,"
        , "                                        -- vcs.change.id: the PR's number. NULL: no PR"
        , "  started.data ->> '$.review_base' AS review_base,"
        , "                                        -- the base a diff with no PR runs from. NULL: a PR's review"
        , "  diff.data ->> '$.lines_added' AS lines_added,"
        , "                                        -- lines the diff adds, from its base to its head, lockfiles and binaries"
        , "                                        -- not counted. NULL: no gather yet, or git could not count them"
        , "  diff.data ->> '$.lines_removed' AS lines_removed"
        , "                                        -- lines it removes, counted alike"
        , "FROM events AS started"
        , "LEFT JOIN events AS diff ON diff.run_id = started.run_id AND diff.seq = ("
        , "  SELECT max(seq) FROM events"
        , "  WHERE run_id = started.run_id AND type = 'gathered'"
        , "    AND data ->> '$.source' = 'diff_index' AND data ->> '$.origin' = 'gathered'"
        , ")"
        , "WHERE started.type = 'started'"
        , "  AND (started.data ->> '$.review_pr' IS NOT NULL OR started.data ->> '$.review_base' IS NOT NULL)"
        ]

sessions :: Text
sessions =
    statement
        [ "CREATE VIEW v_sessions AS"
        , "-- One row per harness session of a run, from the event envelope. Events with no session are left out."
        , "SELECT"
        , "  run_id,                               -- the run"
        , "  session_id,                           -- the harness session"
        , "  min(time) AS started_at,              -- the time of the session's first event in this run"
        , "  max(time) AS last_event_at,           -- the time of its last event in this run"
        , "  count(*) AS event_count,              -- how many events it wrote"
        , "  sum(type = 'handover') AS handover_count,  -- how many handovers it wrote"
        , "  max(CASE WHEN type = 'session_started' THEN data ->> '$.harness' END) AS harness,"
        , "                                        -- the harness, from session_started. NULL: no such event"
        , "  max(CASE WHEN type = 'session_started' THEN data ->> '$.transcript_path' END) AS transcript_path,"
        , "                                        -- the session's transcript file, from session_started"
        , "  max(CASE WHEN type = 'session_started' THEN data ->> '$.request_model' END) AS request_model,"
        , "                                        -- gen_ai.request.model: the model the lead asked for, from session_started."
        , "                                        -- The lead has no span: this is where its model shows"
        , "  max(CASE WHEN type = 'session_started' THEN data ->> '$.provider_name' END) AS provider_name"
        , "                                        -- gen_ai.provider.name of that model, from session_started"
        , "FROM events"
        , "WHERE session_id IS NOT NULL"
        , "GROUP BY run_id, session_id"
        ]

signals :: Text
signals =
    statement
        [ "CREATE VIEW v_signals AS"
        , "-- Friction that the log shows by itself: one row per refusal, refused hand-back,"
        , "-- refused spawn, blocked call, agent error, stop, override, void, extension and stuck question. Voided lines are included."
        , "SELECT"
        , "  run_id,                               -- the run"
        , "  seq,                                  -- the event's seq"
        , "  time,                                 -- the event's time"
        , "  session_id,                           -- the session that wrote it, if any"
        , "  CASE type WHEN 'asked' THEN 'stuck' ELSE type END AS signal,"
        , "                                        -- refused, handback_refused, spawn_refused, tool_denied, agent_error, stop,"
        , "                                        -- overridden, voided, extend or stuck"
        , "  CASE type"
        , "    WHEN 'refused' THEN data ->> '$.code'"
        , "    WHEN 'handback_refused' THEN data ->> '$.error_type'"
        , "    WHEN 'spawn_refused' THEN data ->> '$.reason'"
        , "    WHEN 'tool_denied' THEN coalesce(data ->> '$.denier.hook', 'rule: ' || (data ->> '$.denier.rule'), 'reviewer_' || (data ->> '$.denier.verdict'))"
        , "                                        -- the hook that blocked it, or the reviewer's rule or verdict"
        , "    WHEN 'agent_error' THEN data ->> '$.error_type'"
        , "    WHEN 'stop' THEN data ->> '$.reason'"
        , "    WHEN 'overridden' THEN data ->> '$.to'"
        , "  END AS code,                          -- the refusal or error code, the stop reason or the state an override went to"
        , "  coalesce(data ->> '$.message', data ->> '$.detail', data ->> '$.reason', data ->> '$.question') AS detail"
        , "                                        -- the words that came with it"
        , "FROM events"
        , "WHERE type IN ('refused', 'handback_refused', 'spawn_refused', 'tool_denied', 'agent_error', 'stop', 'overridden', 'voided', 'extend')"
        , "   OR (type = 'asked' AND data ->> '$.question_kind' = 'stuck')"
        ]

{- | gen_ai.conversation.id is read from the log, not stored on the span:
the hook's session stamps the span_started line, and the run is one
conversation, so it is the lead's root session for every span, a span the
spawner started included.

A span's tokens derive from its requests in @v_usage@, keyed on the span's
run and id: a span id is a seq, unique only within its run. A log from
before @v_usage@ has no requests for its spans, so its span_ended totals
stand. The context peak is not a sum, so it stays the stored column.
-}
spans :: Text
spans =
    statement
        [ "CREATE VIEW v_spans AS"
        , "-- Each subagent span with the conversation it belongs to and its tokens. The columns of spans, then:"
        , "WITH"
        , "  requests AS MATERIALIZED ("
        , "    SELECT"
        , "      span_run_id, span_id,"
        , "      sum(input_tokens) AS input_tokens,"
        , "      sum(output_tokens) AS output_tokens,"
        , "      sum(cache_read_input_tokens) AS cache_read_input_tokens,"
        , "      sum(cache_write_input_tokens) AS cache_write_input_tokens"
        , "    FROM v_usage"
        , "    WHERE span_id IS NOT NULL"
        , "    GROUP BY span_run_id, span_id"
        , "  )"
        , "SELECT"
        , "  spans.*,"
        , "  spans.head_revision = spans.base_revision AS no_op,"
        , "                                        -- 1: the agent ended at the commit it started at, so committed nothing."
        , "                                        -- NULL: no head_revision"
        , "  events.session_id AS conversation_id, -- gen_ai.conversation.id: the run's root harness session."
        , "                                        -- NULL: the line that started it named no session"
        , "  coalesce(requests.input_tokens, spans.input_tokens) AS total_input_tokens,"
        , "                                        -- the input of the span's requests in v_usage, else what its end"
        , "                                        -- reported, as a log from before v_usage has. NULL: neither"
        , "  coalesce(requests.output_tokens, spans.output_tokens) AS total_output_tokens,"
        , "                                        -- the output, summed alike"
        , "  coalesce(requests.cache_read_input_tokens, spans.cache_read_input_tokens) AS total_cache_read_input_tokens,"
        , "                                        -- the input read from the cache, summed alike"
        , "  coalesce(requests.cache_write_input_tokens, spans.cache_write_input_tokens) AS total_cache_write_input_tokens"
        , "                                        -- the input written to the cache, summed alike"
        , "FROM spans"
        , "JOIN events ON events.run_id = spans.run_id AND events.seq = spans.id"
        , "LEFT JOIN requests ON requests.span_run_id = spans.run_id AND requests.span_id = spans.id"
        ]

steps :: Text
steps =
    statement
        [ "CREATE VIEW v_steps AS"
        , "-- Each step visit with its length and the agent time inside it."
        , "SELECT"
        , "  step_visits.run_id,                   -- the run"
        , "  step_visits.id AS step_visit_id,      -- the visit"
        , "  step_visits.step,                     -- the flow state"
        , "  step_visits.entered_at,               -- when the run moved in"
        , "  step_visits.left_at,                  -- when it moved on. NULL: the run is here now"
        , "  unixepoch(step_visits.left_at, 'subsec') - unixepoch(step_visits.entered_at, 'subsec') AS duration_seconds,"
        , "                                        -- the visit's length. NULL while open"
        , "  CASE WHEN step_visits.left_at IS NOT NULL THEN coalesce(("
        , "    SELECT sum("
        , "      unixepoch(min(coalesce(spans.ended_at, step_visits.left_at), step_visits.left_at), 'subsec')"
        , "      - unixepoch(max(spans.started_at, step_visits.entered_at), 'subsec'))"
        , "    FROM spans"
        , "    WHERE spans.run_id = step_visits.run_id"
        , "      AND spans.started_at < step_visits.left_at"
        , "      AND coalesce(spans.ended_at, step_visits.left_at) > step_visits.entered_at"
        , "  ), 0) END AS agent_seconds            -- span time inside the visit, summed over parallel agents:"
        , "                                        -- it can pass duration_seconds. NULL while open"
        , "FROM step_visits"
        ]

{- | A slice's size is the slice_merged line's, read from its workers'
commits as the lead recorded the merge
('Facts.Workgraph.Data.Stored.Slice.SliceMerged').
-}
sliceMerges :: Text
sliceMerges =
    statement
        [ "CREATE VIEW v_slice_merges AS"
        , "-- One row per slice merged into the PR branch, and what its workers changed."
        , "SELECT"
        , "  run_id,                               -- the run"
        , "  seq,                                  -- the slice_merged event's seq"
        , "  time,                                 -- when the lead recorded the merge"
        , "  data ->> '$.slice' AS slice,          -- the slice's id"
        , "  data ->> '$.head_sha' AS head_sha,    -- the PR branch's commit after the merge"
        , "  data ->> '$.files' AS files,          -- files changed from the slice's first worker's base_revision to its"
        , "                                        -- last one's head_revision. NULL: no worker's commits were recorded"
        , "  data ->> '$.lines_added' AS lines_added,"
        , "                                        -- lines added in that range, lockfiles and binaries not counted"
        , "  data ->> '$.lines_removed' AS lines_removed"
        , "                                        -- lines removed, counted alike"
        , "FROM events"
        , "WHERE type = 'slice_merged'"
        ]

{- | The best-source law: a request's OTel row wins over its hook's or
plugin's, an estimate, by an explicit rank, so a row stored later never
displaces it. OTel sends no reasoning, so the estimate's fills it in.

A row finds its run when read, never when written. An agent that bound a
child run's session by @state init@ (its @session_started@ names it) is that
child's lead: its rows go to that child run, the latest it bound by the
row's time, else the first, as it reads its brief before it binds. Its span
lives in the parent run, so the role and span still come from the span
lookup. Any other agent's row goes by the
span of its harness agent id started by then, with no end bound, as
SendMessage continues an agent past its span's end. A worker no span claims
goes by the agent that spawned it: to the child run that agent leads, else to
the run of that agent's span, each found as for the agent itself. The agent
above that one is not asked. A session's lead's row, or one still in no run,
goes to the root run of its session whose events span the row's time, the
latest started when runs overlap; else to the latest root run its session was
in by then. A session's subagents share it, and one session drives runs one
after another, or several at once. A row none of these finds is in no run.

A lead's step is its own run's at the row's time ('stepAt'), else the step
that spawned it, as before its run began. A worker's is the step that spawned
it, also when it outlives that step, else its run's step at the time.

@roots@, @agents@ and @leads@ are materialized: read per row, @v_sessions@
would group every event again for each request. @placed@ is plain on purpose,
so SQLite skips the step lookup for a reader that takes no step, as @v_spans@.
-}
usage :: Text
usage =
    statement $
        [ "CREATE VIEW v_usage AS"
        , "-- One row per model request: its best usage row, and the run it belongs to."
        , "WITH"
        , "  roots AS MATERIALIZED ("
        , "    SELECT sessions.session_id, sessions.run_id, sessions.started_at, sessions.last_event_at"
        , "    FROM v_sessions AS sessions"
        , "    JOIN runs ON runs.id = sessions.run_id"
        , "    WHERE runs.parent_run_id IS NULL"
        , "  ),"
        , "  agents AS MATERIALIZED ("
        , "    SELECT run_id, id, harness_agent_id, started_at FROM spans WHERE harness_agent_id IS NOT NULL"
        , "  ),"
        , "  leads AS MATERIALIZED ("
        , -- The CAST is for speed: ->> has no affinity, so without it SQLite makes no
          -- automatic index and scans every lead for each request.
          "    SELECT CAST(data ->> '$.agent' AS TEXT) AS harness_agent_id, run_id, time FROM events"
        , "    WHERE type = 'session_started' AND data ->> '$.agent' IS NOT NULL"
        , "  ),"
        , "  ranked AS ("
        , "    SELECT"
        , "      usage.*,"
        , "      row_number() OVER ("
        , "        PARTITION BY request_id"
        , "        ORDER BY CASE source WHEN 'otel' THEN 0 ELSE 1 END, source"
        , "      ) AS rank,                        -- 1: the request's best row. A hook and a plugin never share a request"
        , "      max(reasoning_output_tokens) OVER (PARTITION BY request_id) AS reported_reasoning"
        , "    FROM usage"
        , "  ),"
        , "  placed AS ("
        , "    SELECT"
        , "      ranked.*,"
        , "      ranked.agent_id IS NULL OR ranked.agent_id IN (SELECT harness_agent_id FROM leads) AS lead,"
        , "      coalesce("
        ]
            <> map ("        " <>) (runLedBy "ranked.agent_id")
            <> ["        , span.run_id,"]
            <> map ("        " <>) (runLedBy "ranked.parent_agent_id")
            <> [ "      , ("
               ]
            <> map ("        " <>) (latestSpan "agents.run_id" "ranked.parent_agent_id")
            <> [ "      ), ("
               , "        SELECT roots.run_id FROM roots"
               , "        WHERE roots.session_id = ranked.session_id"
               , "          AND roots.started_at <= ranked.time AND ranked.time <= roots.last_event_at"
               , "        ORDER BY roots.started_at DESC"
               , "        LIMIT 1"
               , "      ), ("
               , "        SELECT roots.run_id FROM roots"
               , "        WHERE roots.session_id = ranked.session_id AND roots.started_at <= ranked.time"
               , "        ORDER BY roots.started_at DESC"
               , "        LIMIT 1"
               , "      )) AS run_id,"
               , "      span.agent_role AS role,"
               , "      span.step AS spawn_step,"
               , "      span.id AS span_id,"
               , "      span.run_id AS span_run_id"
               , "    FROM ranked"
               , "    LEFT JOIN spans AS span ON (span.run_id, span.id) = ("
               ]
            <> map ("      " <>) (latestSpan "agents.run_id, agents.id" "ranked.agent_id")
            <> [ "    )                                   -- a continued agent has several spans: the latest started by the row's time"
               , "    WHERE ranked.rank = 1"
               , "  )"
               , "SELECT"
               , "  placed.source,                        -- otel, hook or plugin: whose counts these are"
               , "  placed.request_id,                    -- the provider's id of the request"
               , "  placed.session_id,                    -- the harness session that sent it"
               , "  placed.agent_id,                      -- the harness agent that sent it. NULL: the session's lead"
               , "  placed.parent_agent_id,               -- the agent that spawned it. NULL: none known"
               , "  placed.time,                          -- when the request ran"
               , "  placed.model,                         -- the model that answered"
               , "  placed.effort,                        -- the effort level it named. NULL: none sent"
               , "  placed.input_tokens,                  -- every input token, the cache's reads and writes included"
               , "  placed.cache_read_input_tokens,       -- input tokens read from the cache"
               , "  placed.cache_write_input_tokens,      -- input tokens written to the cache"
               , "  placed.cache_write_5m_input_tokens,   -- of those, for 5 minutes. NULL: split unknown"
               , "  placed.cache_write_1h_input_tokens,   -- of those, for 1 hour. NULL: split unknown"
               , "  placed.output_tokens,                 -- every output token, the reasoning included"
               , "  coalesce(placed.reasoning_output_tokens, placed.reported_reasoning) AS reasoning_output_tokens,"
               , "                                        -- the row's own, else another source's for the request. NULL: none reported"
               , "  placed.source <> 'otel' AS estimated, -- 1: no OTel row for the request; the counts are a hook's or a plugin's"
               , "  placed.lead,                          -- 1: run_id's lead sent it: the session's own, or the agent whose"
               , "                                        -- state init bound that run"
               , "  placed.run_id,                        -- the child run the agent leads, else the run of the agent's span, else"
               , "                                        -- the same two of the agent that spawned it, else"
               , "                                        -- the latest root run whose session's events span the row's time, else"
               , "                                        -- the latest the session was in by then. NULL: in no run"
               , "  placed.role,                          -- the agent's role. NULL: no span of the agent"
               , "  coalesce("
               , "    CASE WHEN NOT placed.lead THEN placed.spawn_step END,"
               ]
            <> map ("    " <>) (stepAt "placed.run_id" "placed.time")
            <> [ "    , placed.spawn_step"
               , "  ) AS step,                            -- a lead's: its run's step at the row's time, else the step that spawned it."
               , "                                        -- A worker's: the step that spawned it, else its run's step at the time."
               , "                                        -- NULL: neither known"
               , "  placed.span_id,                       -- the agent's span, in the run that started it: a child run's lead's"
               , "                                        -- is in the parent run. NULL: no span"
               , "  placed.span_run_id                    -- the run that started that span: with span_id, the span's key."
               , "                                        -- NULL: no span"
               , "FROM placed"
               ]

{- | The child run the agent in this column leads at the row's time, as SQL: the
latest it bound by then, else the first. NULL: it leads none. It reads the
@leads@ and @ranked@ of 'usage'.

An agent that led two runs counts its workers in the later one, also a worker
still at work for the first.
-}
runLedBy :: Text -> [Text]
runLedBy agentColumn =
    [ "coalesce(("
    , "  SELECT leads.run_id FROM leads"
    , "  WHERE leads.harness_agent_id = "
        <> agentColumn
        <> " AND leads.time <= ranked.time"
    , "  ORDER BY leads.time DESC"
    , "  LIMIT 1"
    , "), ("
    , "  SELECT leads.run_id FROM leads"
    , "  WHERE leads.harness_agent_id = " <> agentColumn
    , "  ORDER BY leads.time"
    , "  LIMIT 1"
    , "))"
    ]

{- | These columns of the latest span of the agent in this column started by the
row's time, as SQL for a subquery: no row when it has none. It reads the
@agents@ and @ranked@ of 'usage'.
-}
latestSpan :: Text -> Text -> [Text]
latestSpan columns agentColumn =
    [ "SELECT " <> columns <> " FROM agents"
    , "WHERE agents.harness_agent_id = "
        <> agentColumn
        <> " AND agents.started_at <= ranked.time"
    , "ORDER BY agents.started_at DESC"
    , "LIMIT 1"
    ]

{- | The step a run was in at a time, as a scalar subquery in parentheses, from
SQL for the run's id and the time: its last visit begun by then. NULL: none.
The highest id is the last, as one command can move a run twice in an instant.

Qualify both arguments by their table, such as @placed.run_id@: a bare
@run_id@ is the visit's own column, so it matches every run. No argument may
read a table named @visit@.
-}
stepAt :: Text -> Text -> [Text]
stepAt = lastVisit "<="

{- | 'stepAt' without a visit begun at that very time. One command stamps all it
logs with one time, so what it logs beside a move belongs to the step it left.
-}
stepBefore :: Text -> Text -> [Text]
stepBefore = lastVisit "<"

-- | The step of a run's last visit whose start compares so to the time.
lastVisit :: Text -> Text -> Text -> [Text]
lastVisit comparison runColumn timeColumn =
    [ "("
    , "  SELECT visit.step FROM step_visits AS visit"
    , "  WHERE visit.run_id = "
        <> runColumn
        <> " AND visit.entered_at "
        <> comparison
        <> " "
        <> timeColumn
    , "  ORDER BY visit.id DESC"
    , "  LIMIT 1"
    , ")"
    ]
