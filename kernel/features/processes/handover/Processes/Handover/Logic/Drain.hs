-- | Whether a session is in handover mode, and whether its drain holds new work back.
module Processes.Handover.Logic.Drain (
    modeOf,
    drainedBy,
    paceOf,
    drainPace,
    spawnMode,
) where

import Processes.Handover.Data.Derived.Drain (
    DrainPace (..),
    Handing (..),
    Mode (..),
 )
import Processes.Handover.Data.Stored.SelfResume (SelfResume (DrainStarted))
import Processes.Handover.Logic.Handout (handsOver)
import Processes.Handover.Logic.Marks (draining, sinceOwnClaim)
import Run.Event (Envelope (..), Event (SelfResumed))
import Shared.Stored.FlowName (FlowName (..))
import Shared.Stored.Id (SessionId)
import Shared.Stored.StepArtifact (RunFlow, runFlowName)

{- | The caller session's 'Mode', from the run's log (oldest first): once
it logged a @drain_started@ itself since it last took the run over ('sinceOwnClaim'),
draining until a handover follows its
newest one, then handed over. A caller with no session cannot be told from the one that
drained, so it knows only the run's drain.
-}
modeOf :: Maybe SessionId -> [Envelope] -> Mode
modeOf session logged = case session of
    Nothing
        | draining (map (.event) logged) -> HandsOver Drains
        | otherwise -> Leads
    Just own -> case break (drainedBy (Just own)) (reverse (sinceOwnClaim session logged)) of
        (_, []) -> Leads
        (since, _ : _)
            | any handsOver since -> HandsOver HandedOn
            | otherwise -> HandsOver Drains

-- | The envelope is a @drain_started@ of this session; with none, of any.
drainedBy :: Maybe SessionId -> Envelope -> Bool
drainedBy session envelope =
    all ((== envelope.session) . Just) session
        && not (null [() | SelfResumed (DrainStarted _) <- [envelope.event]])

-- | Chief serves the user and its agents all through its drain, so nothing holds it.
paceOf :: FlowName -> DrainPace
paceOf = \case
    EngineerFlow -> HoldsNewWork
    TenXFlow -> HoldsNewWork
    ArchitectFlow -> HoldsNewWork
    UpgraderFlow -> HoldsNewWork
    FleetFlow -> LeadPaces
    ReviewFlow -> HoldsNewWork
    PrReviewFlow -> HoldsNewWork

-- | What a drain does to the lead of a run of this flow.
drainPace :: RunFlow -> DrainPace
drainPace = paceOf . runFlowName

{- | The mode a spawn is judged in ('Processes.Handover.Logic.Spawn.spawnRefusal'): a lead that paces its own
drain spawns as one that leads, until it handed over.
-}
spawnMode :: DrainPace -> Mode -> Mode
spawnMode pace mode = case (pace, mode) of
    (LeadPaces, HandsOver Drains) -> Leads
    (LeadPaces, HandsOver HandedOn) -> mode
    (LeadPaces, Leads) -> mode
    (HoldsNewWork, _) -> mode
