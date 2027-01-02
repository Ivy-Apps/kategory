-- | The refusal codes whose fix is @state next@.
module App.Testlib.Continues (continues) where

import Data.Text (Text)

{- | Where the remedy is to go on with the run or wait for a worker: its fix
is @state next@ (D3), and only these codes' may be. A wrong child's or
reviewer's id gets it too: the refusal holds only the id given, and @next@
names the run's own. So does a review event's that no command writes yet:
a shard, a read or a finding, and a concern's raise or drop, which a
concern no hand-back left or one settled refuses; a triage's decisions are refused with
their own fix.
A gap or need to close gets it only when the run has none open; an event
refused, only at a state that records none; a void, only of the run's started
line or of one that ended the autonomous mode; a replaced instruction, only
for the mode's own line, which no @state record@ logs; the outcome that ends the
run, only while a question waits for triage, and @next@ prints how to settle it.
-}
continues :: [Text]
continues =
    [ "started_twice"
    , "not_skippable"
    , "still_open"
    , "nothing_to_extend"
    , "asked_twice"
    , "not_pending"
    , "answered_otherwise"
    , "never_asked_of"
    , "still_running"
    , "spawned_twice"
    , "unknown_child"
    , "child_over"
    , "at_work"
    , "untasked_child"
    , "awaits_user"
    , "busy"
    , "unmerged"
    , "task_merged"
    , "unsettled"
    , "unstopped"
    , "not_live"
    , "version_done"
    , "out_of_retries"
    , "out_of_successors"
    , "out_of_attempts"
    , "ends_in_triage"
    , "ended_already"
    , "reviewer_locked"
    , "unknown_reviewer"
    , "reviewer_exists"
    , "reviewer_dropped"
    , "unknown_finding"
    , "unknown_concern"
    , "concern_settled"
    , "unknown_cause"
    , "finding_id_taken"
    , "shard_id_taken"
    , "unknown_shard"
    , "mixed_shards"
    , "shard_reviewed"
    , "shard_outside_plan"
    , "owner_outside_plan"
    , "nothing_to_defer"
    , "deferred_twice"
    , "gathered_twice"
    , "gather_incomplete"
    , "not_this_round"
    , "not_at_fan"
    , "void_breaks"
    , "span_not_open"
    , "epic_exists"
    , "unknown_gap"
    , "no_open_need"
    , "no_active_instruction"
    , "outside_run_tree"
    , "not_chiefs_run"
    , "revives_mode"
    , "no_edge"
    , "out_of_budget"
    , "strict_hatch"
    , "unready_research"
    ]
