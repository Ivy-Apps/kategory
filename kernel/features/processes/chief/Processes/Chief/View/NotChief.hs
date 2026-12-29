-- | Why a session is not chief, and how it can be.
module Processes.Chief.View.NotChief (
    notChief,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text qualified as Text
import Engine.Run.Codec (stopText)
import Processes.Hooks.Api (flowSkill, leadSkillName)
import Run.Caller qualified as Caller
import Run.Commands (reopenInit, resumeInit)
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (commented)
import Shared.FixLine qualified as FixLine
import Shared.Stored.FlowName (LedFlow (Fleet), flowText)
import Shared.Stored.Id (AgentId (..), runIdText, sessionText)
import Shared.Stored.StepArtifact (RunFlow (..), runFlowName)

{- | Why this session is not chief, and how it can be. A run is taken over by
@state init --resume@ run alone: its bind is read off its output.
-}
notChief :: Caller.NotChief Failure -> Failure
notChief = \case
    Caller.NoSession ->
        refused
            "no session"
            "STATE_SESSION names none, so no run is known to be this session's"
            (pure "run it from the agent session that leads the fleet run")
    Caller.NoFleetRun session others ->
        refused
            ("session " <> sessionText session)
            ( "it started or took over no fleet run"
                <> case others of
                    [] -> ""
                    _ : _ ->
                        ", only "
                            <> Text.intercalate
                                ", "
                                [ runIdText run <> " (" <> flowText (runFlowName flow) <> ")"
                                | (run, flow) <- others
                                ]
            )
            (resumeCleared :| [startOne])
    Caller.CannotTell unread -> unread
    Caller.NotUsers run ->
        ofRun run "another run or a caller started it, not the user" (pure startOne)
    Caller.RunOver run (Caller.Halted stop) ->
        ofRun
            run
            ("it stopped: " <> stopText stop)
            (pure (reopenInit run (FixLine.slot FixLine.WhySlot) `commented` "run alone"))
    Caller.RunOver run Caller.Finished -> ofRun run "it finished" (pure startOne)
    Caller.Unbound run ->
        ofRun
            run
            "no session took it over"
            (pure (resumeInit run `commented` "run alone"))
    Caller.LedBySession run other ->
        ofRun
            run
            ("session " <> sessionText other <> " leads it")
            (pure (resumeInit run `commented` "run alone, to take it over from that session"))
    Caller.LedBySubagent run agent ->
        ofRun
            run
            ("subagent " <> agent.agentIdText <> " of this session took it over")
            ( pure
                ( resumeInit run
                    `commented` "run alone in a new session: in this one it changes nothing"
                )
            )
  where
    refused = Failure BadInput
    ofRun run = refused ("run " <> runIdText run)
    resumeCleared =
        ("state init --resume " <> FixLine.slot FixLine.RunSlot)
            `commented` ( "run alone, when this session was cleared while it led one: find its id with "
                            <> fleetRunsQuery
                        )
    -- The log links no cleared session to the one it was, so the query lists every live fleet run.
    fleetRunsQuery =
        "state sql \"SELECT id, notes_dir FROM runs LEFT JOIN run_states ON run_id = id WHERE flow = '"
            <> flowText (runFlowName (Leads Fleet))
            <> "' AND coalesce(status, 'active') = 'active' ORDER BY created_at DESC\""
    startOne = ("/" <> leadSkillName (flowSkill Fleet)) `commented` "starts a fleet run"
