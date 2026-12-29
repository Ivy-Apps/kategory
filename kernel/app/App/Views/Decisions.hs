{- | @v_decisions@: what the agents of a run settled without the user, in one
shape: a logged decision, the lead's ruling on a question, and an answer chief
gave on its own proof.

Chief's answer is logged again in each child run it is relayed down to, @by@
the parent run, so only the line @by@ the user counts.
A user who overrules chief or a lead leaves the line and logs an instruction
about its question. The proof quotes the user's private words, so no column
reads it.

@withheld@ errs on hiding. A run's own question may be of a milder kind than
the same question in another run, and a log the fold refuses has no questions,
so it reads every run's log for the kind, voided lines too, and hides an answer
whose question is missing.

@source_run_ids@ errs the same way. A lead asks under its own id for a child it
retries, and a relayed question names only the next child down, so the runs
that asked are read from every run's log, voided lines too. The lead of a child
run is also logged by its role alone, whose run no line names: that source is a
null.
-}
module App.Views.Decisions (decisions) where

import Data.Text (Text)
import Engine.Store.Projection (enumIn)
import Run.Role (ledBy, roleText)
import Run.Table (heads)

{- | The view's lines, from the SQL for the step a run was in: it takes the
run's id and the time, each qualified by its table.
-}
decisions :: (Text -> Text -> [Text]) -> [Text]
decisions stepAt =
    [ "CREATE VIEW v_decisions AS"
    , "-- What agents decided without the user: one row per logged decision, ruling of a lead and answer"
    , "-- chief gave on its own. Voided lines, answers the user gave and what the user overruled are left out."
    , "WITH"
    , "  unvoided AS NOT MATERIALIZED ("
    ]
        <> indented (indented unvoided)
        <> [ "  ),"
           , "  security AS MATERIALIZED ("
           , "    SELECT data ->> '$.qid' AS qid FROM events"
           , "    WHERE type IN ('asked', 'retagged') AND data ->> '$.question_kind' = 'security'"
           , "  ),"
           , "  askers AS MATERIALIZED ("
           , "    SELECT data ->> '$.qid' AS qid, data ->> '$.from.run' AS run_id FROM events"
           , "    WHERE type = 'asked' AND data ->> '$.from.kind' <> 'self'"
           , "      AND coalesce(data ->> '$.from.role', '') NOT IN " <> enumIn runless
           , "    UNION"
           , "    SELECT data ->> '$.qid', data ->> '$.child' FROM events"
           , "    WHERE type = 'handed_back' AND data ->> '$.kind' = 'asks_up'"
           , "  ),"
           , "  held AS MATERIALIZED ("
           , "    SELECT run_id, id, origin_run_id || ':' || origin_question_id AS qid, text FROM questions"
           , "  ),"
           , "  logged AS ("
           , "    SELECT run_id, seq, time, type, data, data ->> '$.qid' AS qid FROM unvoided"
           , "    WHERE type = 'decision'"
           , "       OR ((type = 'ruled' OR (type = 'answered'"
           , "             AND data ->> '$.decided_by.kind' = 'proven' AND data ->> '$.by.kind' = 'user'))"
           , "           AND NOT EXISTS ("
           , "             SELECT 1 FROM unvoided AS said"
           , "             WHERE said.run_id = unvoided.run_id AND said.type = 'instructed'"
           , "               AND said.data ->> '$.about.qid' = unvoided.data ->> '$.qid'"
           , "           ))"
           , "  )"
           , "SELECT"
           , "  logged.run_id AS run_id,              -- the run"
           , "  logged.seq AS seq,                    -- the event's seq"
           , "  logged.time AS time,                  -- when it was logged"
           ]
        <> indented (stepAt "logged.run_id" "logged.time")
        <> [ "  AS step,                              -- the step the run was in then. NULL: none known"
           , "  CASE logged.type"
           , "    WHEN 'decision' THEN coalesce(logged.data ->> '$.by.role', 'lead')"
           , "    WHEN 'ruled' THEN 'lead'"
           , "    WHEN 'answered' THEN 'chief'"
           , "  END AS who,                           -- who decided: lead, chief or the worker's role"
           , "  coalesce(logged.data ->> '$.important', 0) AS important,"
           , "                                        -- 1: a call the user would want to see"
           , "  logged.type <> 'decision' AND ("
           , "    EXISTS (SELECT 1 FROM security WHERE security.qid = logged.qid)"
           , "    OR NOT EXISTS (SELECT 1 FROM held WHERE held.run_id = logged.run_id AND held.qid = logged.qid)"
           , "  ) AS withheld,                        -- 1: a public text may not show the words. Its question is of security"
           , "                                        -- in some run, or missing in this one"
           , "  ("
           , "    SELECT held.text FROM held"
           , "    WHERE held.run_id = logged.run_id AND held.qid = logged.qid"
           , "    ORDER BY held.id DESC"
           , "    LIMIT 1"
           , "  ) AS question,                        -- the question it settles. NULL: a logged decision, or a missing question"
           , "  CASE"
           , "    WHEN logged.qid IS NOT NULL THEN ("
           , "      SELECT json_group_array(run_id ORDER BY run_id) FROM ("
           , "        SELECT substr(logged.qid, 1, instr(logged.qid, ':') - 1) AS run_id"
           , "        UNION"
           , "        SELECT askers.run_id FROM askers WHERE askers.qid = logged.qid"
           , "      )"
           , "    )"
           , "    WHEN logged.data ->> '$.by.role' NOT IN "
                <> enumIn runless
                <> " THEN json_array(NULL)"
           , "  END AS source_run_ids,                -- a JSON array of the runs its words come from beside run_id: each that asked"
           , "                                        -- its question, by any run's log. A null in it: a run no log names, as of a role"
           , "                                        -- that may lead one. NULL: no other run"
           , "  CASE logged.type"
           , "    WHEN 'decision' THEN logged.data ->> '$.words'"
           , "    WHEN 'ruled' THEN logged.data ->> '$.answer' || ' - ' || (logged.data ->> '$.reason')"
           , "      || '. Cost: ' || (logged.data ->> '$.cost')"
           , "    WHEN 'answered' THEN logged.data ->> '$.answer'"
           , "  END AS words                          -- what was decided, as written. A ruling: <answer> - <reason>. Cost: <cost>"
           , "FROM logged"
           ]
  where
    indented = map ("  " <>)

{- | The roles known to lead no run: each works in the run of the lead that
spawned it. A role the kernel does not name is not one, as it may lead a run.
-}
runless :: [Text]
runless = [roleText role | role <- heads, null (ledBy role)]

{- | The lines of a SELECT of the events the view reads that no line voids. The
types come first: the check for a void is too slow to run on every event.
-}
unvoided :: [Text]
unvoided =
    [ "SELECT * FROM events"
    , "WHERE type IN ('decision', 'ruled', 'answered', 'instructed')"
    , "  AND NOT EXISTS ("
    , "    SELECT 1 FROM events AS void"
    , "    WHERE void.run_id = events.run_id AND void.type = 'voided' AND void.data ->> '$.seq' = events.seq"
    , "  )"
    ]
