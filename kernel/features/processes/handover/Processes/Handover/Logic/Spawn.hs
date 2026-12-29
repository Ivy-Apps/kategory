-- | Which spawns a lead may make: the cap on child leads, and what a drain still owes or refuses.
module Processes.Handover.Logic.Spawn (
    maxChildLeads,
    childLeadsAtWork,
    childLeadTasks,
    childLeadRoom,
    owing,
    heldRefusal,
    spawnRefusal,
    spawnsInHandover,
) where

import Data.List (genericLength)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Plan.Work (Work (..))
import Engine.Run.Stored.Event (EngineEvent (Restarted, SpanStarted))
import Engine.Run.Stored.Span (SpanStart (..), isSpawn)
import Facts.Workgraph.Api (WorkgraphEvent (Spawning))
import Numeric.Natural (Natural)
import Processes.Handover.Data.Derived.Drain (
    Handing (..),
    Held (..),
    Mode (..),
    Owing (..),
 )
import Processes.Handover.Data.Stored.SelfResume (SpawnRefusal (..))
import Processes.Handover.Logic.Drain (drainedBy)
import Run.Event (Envelope (..), Event (OfEngine, OfWorkgraph))
import Run.Role (leads)
import Run.State (RunState (..))
import Shared.List (lastMaybe)
import Shared.Stored.Id (SessionId, TaskRef (..))
import Shared.Stored.StepArtifact (TaskId)

-- | The child leads (engineers) a 10x runs at once.
maxChildLeads :: Natural
maxChildLeads = 10

-- | The child leads (the 10x's engineers) at work across the run's fan-outs.
childLeadsAtWork :: RunState -> Natural
childLeadsAtWork = genericLength . childLeadTasks

-- | The tasks of the child leads at work across the run's fan-outs.
childLeadTasks :: RunState -> [TaskId]
childLeadTasks state = [task | fan <- Map.elems state.fans, task <- Set.toList fan.atWork]

-- | How many more child leads may start now, under 'maxChildLeads'.
childLeadRoom :: RunState -> Natural
childLeadRoom state = maxChildLeads - min maxChildLeads (childLeadsAtWork state)

{- | The session's 'Owing', from the run's log (oldest first): each task
recorded @spawning@ before its newest @drain_started@ owes one spawn, and
each spawn of the lead that is no researcher's pays the oldest debt. The
hook asking about a spawn leaves out that spawn's own span. A @spawning@
since the drain is new work, so it owes none; a restart frees every task's
worker, so it clears them all. The spawn hook sees only a role, never the
task, so a spawn matches a record by count, not by task.
-}
owing :: Maybe SessionId -> [Envelope] -> Owing
owing session logged = maybe OwesNone Owes (nonEmpty (foldl' owe [] tallies))
  where
    drainAt = maybe 0 fst . lastMaybe . filter (drainedBy session . snd) $ indexed
    indexed = zip [0 :: Int ..] logged
    tallies =
        [ tally
        | (at, envelope) <- indexed
        , tally <- tallyOf (at < drainAt) envelope.event
        ]
    owe :: [TaskId] -> Tally -> [TaskId]
    owe owed = \case
        Records task -> owed <> [task]
        Pays -> drop 1 owed
        Clears -> []

-- | What an event does to a drain's debt of spawns ('owing').
data Tally = Records TaskId | Pays | Clears

{- | The event's 'Tally', before the drain or since it: a @spawning@ owes
only before it; a spawn the lead made itself (its span under no other)
pays, a researcher's apart.
-}
tallyOf :: Bool -> Event -> [Tally]
tallyOf beforeDrain event =
    [Records ref.task | beforeDrain, OfWorkgraph (Spawning ref) <- [event]]
        <> [ Pays
           | OfEngine (SpanStarted start@SpanStart {role, parent = Nothing}) <- [event]
           , isSpawn start
           , not (spawnsInHandover (Just role))
           ]
        <> [Clears | OfEngine Restarted <- [event]]

-- | A held spawn's refusal, as the log records it.
heldRefusal :: Held -> SpawnRefusal
heldRefusal = \case
    HeldByDrain -> Draining
    HeldAtCap -> AtCap

{- | Why the lead may not spawn this role, in this mode, its drain owing so,
and with these child leads at work: in handover mode, any but a researcher,
unless the drain owes the spawn; no child lead past the cap.
-}
spawnRefusal ::
    Mode -> Owing -> Natural -> Maybe AgentRole -> Maybe Held
spawnRefusal mode owed leadsAtWork role = case mode of
    Leads -> capped
    HandsOver Drains -> case owed of
        Owes _ -> capped
        OwesNone -> held
    HandsOver HandedOn -> held
  where
    held = if spawnsInHandover role then capped else Just HeldByDrain
    capped
        | isJust (leads =<< role) && leadsAtWork >= maxChildLeads = Just HeldAtCap
        | otherwise = Nothing

{- | Whether a lead in handover mode may spawn this role: a researcher may
find what the handover needs; every other role is new work a fresh session
would lose.
-}
spawnsInHandover :: Maybe AgentRole -> Bool
spawnsInHandover = (== Just (AgentRole "researcher"))
