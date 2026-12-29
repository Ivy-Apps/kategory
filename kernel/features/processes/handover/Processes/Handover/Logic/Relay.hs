{- | How a run's lead hands its run on to a fresh session when its context
fills (#649), decided from the run's log alone:

@
context warn limit   drain_started       handover mode: owed spawns, then researchers alone ('Processes.Handover.Logic.Spawn.spawnRefusal'); chief's holds none ('Processes.Handover.Logic.Drain.paceOf')
no agent at work     handover            drain_finished, then the handover (@state handover@)
state relay          successor_launched, or relay_refused ('relay')
successor started    session_started, then predecessor_ended
context stop limit   hard_stop_crossed   past its hard stop: the lead hands over and relays now
@

Handover mode starts at the warn limit and may run past it: the hard stop
lies far beyond (@hooks/context.json@), and is no dead stop either. A lead
that reaches it is told again to hand over and run the launcher.

A drain lasts from a @drain_started@ to the next handover. Handover mode
('Mode') belongs to the session that drained and lasts until it ends or the
run is taken over in that same session, as a subagent does: its
successor, or a session resumed by hand after a drain with no handover, leads
until its own warn limit. While it drains, it still
spawns the agent of each task it recorded @spawning@ before ('Processes.Handover.Logic.Spawn.owing'): the
drain waits on that task. Chief's drain holds no work back: it is told how
to drain, and only its handover waits for the agents at work ('DrainPace').
A relay lets one successor
start per handover, and none once the run stopped (@state stop@, the kill
switch), finished, or started 'maxRestarts' successors: the user then
resumes by hand. The successor's session is titled by the run's slug, chief's
by its role and day ('Processes.Handover.Logic.Title.sessionTitle'). The 10x runs at
most 'Processes.Handover.Logic.Spawn.maxChildLeads' child leads at once.

This module holds the relay and what follows it. Its neighbours hold the rest:
"Processes.Handover.Logic.Drain" the mode, "Processes.Handover.Logic.Spawn"
the spawns and their cap, "Processes.Handover.Logic.Title" the title.
-}
module Processes.Handover.Logic.Relay (
    relay,
    relayLogged,
    predecessorEnded,
    endWaitHolds,
    origin,
    maxRestarts,
    relayPoll,
    relayBase,
) where

import Data.List (find)
import Data.Maybe (listToMaybe)
import Data.Time (NominalDiffTime)
import Engine.Run.Stored.Event (EngineEvent (SessionStarted), Session (..))
import Numeric.Natural (Natural)
import Processes.Handover.Data.Derived.Drain (Drain (..))
import Processes.Handover.Data.Derived.Relay (EndWait (..), Relay (..))
import Processes.Handover.Data.Stored.SelfResume (
    Launch (..),
    RelayRefusal (..),
    SelfResume (..),
    Successor,
 )
import Processes.Handover.Logic.Marks (
    Mark (..),
    marksOf,
    restarts,
    sinceHandover,
 )
import Processes.Hooks.Data.Stored.Observation (Observation (WakeArmed))
import Run.Event (Envelope (..), Event (..))
import Run.Lifecycle (Standing (..))
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.StepArtifact (Branch (..), mainBranch)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Trigger (Trigger (..))

-- | The successors a run may start, one per handover: the next handover asks the user.
maxRestarts :: Natural
maxRestarts = 50

{- | The relay of a run that stands so, with its agents so, from its log: a
successor per handover not yet relayed, while the run goes on, no agent is
at work, and its restart, this handover's number, is at most 'maxRestarts'. The kill switch is
checked first, so a stopped run never relays.
-}
relay :: Standing -> Drain -> [Event] -> Relay
relay standing drain events = case (standing, unrelayed, drain) of
    (RunStopped _, _, _) -> Refuse StoppedRun
    (RunFinished, _, _) -> Refuse FinishedRun
    (RunActive, False, _) -> NothingToRelay
    (RunActive, True, _) | count > maxRestarts -> Refuse RestartCap
    (RunActive, True, Busy _) -> Refuse AgentsAtWork
    (RunActive, True, Drained) -> Relay count
  where
    count = restarts events
    unrelayed = Handed `elem` newest && Launched `notElem` sinceHandover newest
    newest = marksOf events

{- | What a relay logs: the launch it allows, or its refusal, once per
handover, so a launcher asked again and again logs it once.
-}
relayLogged :: (Natural -> Successor) -> Relay -> [Event] -> [SelfResume]
relayLogged successorAt decided events = case decided of
    Relay n -> [SuccessorLaunched (Launch (successorAt n) n)]
    NothingToRelay -> []
    Refuse why
        | Just why == lastRefusal -> []
        | otherwise -> [RelayRefused why]
  where
    lastRefusal =
        listToMaybe [refused | RefusedRelay refused <- sinceHandover (marksOf events)]

-- | What @state relay ended@ logs: the predecessor's end, once per successor launched.
predecessorEnded :: [Event] -> [SelfResume]
predecessorEnded events =
    [ PredecessorEnded
    | find (`elem` [Launched, Ended]) (marksOf events)
        == Just Launched
    ]

{- | Whether what the end step waits for holds, from the run's lines
(oldest first), since the newest @successor_launched@: an earlier launch's
answer is no answer for this one.

* 'Bound': a @session_started@ by @state init@. Only another session logs
one, or another agent of the same session after a handover
("Processes.Hooks.Logic.Session"), never the predecessor itself. A session
revived by hand logs its harness's start instead.
* 'Idle': a @wake_armed@ by the session that launched the successor. Its
lead's every turn end logs one, while the run is live.
-}
endWaitHolds :: EndWait -> [Envelope] -> Bool
endWaitHolds wait envelopes = case break launched (reverse envelopes) of
    (_, []) -> False
    (since, launch : _) -> any (holds launch.session) since
  where
    launched envelope = not (null [() | SelfResumed (SuccessorLaunched _) <- [envelope.event]])
    holds predecessor envelope = case wait of
        Bound ->
            or
                [byInit session.trigger | OfEngine (SessionStarted session) <- [envelope.event]]
        Idle ->
            or
                [ Just armer == predecessor
                | Observed (WakeArmed _) <- [envelope.event]
                , Just armer <- [envelope.session]
                ]
    byInit = \case
        ByInit _ -> True
        ByHarness _ -> False

{- | Where the run's lead was launched, its successor's directory: the
launch dir of the run's first @session_started@ that names one. Every
session's row names its own launch dir, and only the first counts, so a
resumed run keeps it: @origin (a <> b) = origin a <|> origin b@. That first
row is the bind at @state init@, a best-effort hook: when it is missed, a
later session's launch dir is the origin. A run whose harness names none has
no origin.
-}
origin :: [Event] -> Maybe AbsPath
origin events =
    listToMaybe
        [ dir
        | OfEngine (SessionStarted session) <- events
        , Just dir <- [session.launchDir]
        ]

-- | How long @state relay await@ sleeps between two polls of the run.
relayPoll :: NominalDiffTime
relayPoll = 1

-- | The commit a relay's own worktree starts at: origin's main as the last fetch left it ('App.Shell.Handover.relayBaseFetched').
relayBase :: Branch
relayBase = Branch ("origin/" <> Artifact.branchText mainBranch)
