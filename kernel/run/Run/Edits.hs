{- | What a fact asks to change, as the events the run logs for it, and back:
the facts name no 'Event'.
-}
module Run.Edits (slotEvent, slotEdits, groupEvent, revisionsIn) where

import Data.Foldable (toList)
import Data.Maybe (mapMaybe)
import Facts.Review.Logic.Evolve (SlotEdit (..))
import Facts.Review.Logic.Verifiers (GroupEdit (..))
import Facts.Workgraph.Logic.Slice qualified as Slice
import Run.Event (
    Envelope (..),
    Event (..),
    spansOf,
 )
import Shared.Stored.Id (SliceId, SpanId)
import Shared.Stored.StepArtifact (Sha)

slotEvent :: SlotEdit -> Event
slotEvent = \case
    PlantSlot placed -> ReviewerPlanted placed
    DropSlot slot -> ReviewerDropped slot

-- | The edits of the plan's slots among these events.
slotEdits :: [Event] -> [SlotEdit]
slotEdits = mapMaybe $ slot . editOf
  where
    slot = \case
        Slot edit -> Just edit
        SpanHead _ _ -> Nothing
        NoEdit -> Nothing

groupEvent :: GroupEdit -> Event
groupEvent = \case
    PlantGroup group findings -> VerifierPlanted group findings
    LeavePastCap findings -> VerifiersPastCap findings

-- | 'Slice.revisionsIn' of these lines.
revisionsIn :: (Foldable t) => SliceId -> t Envelope -> Maybe (Sha, Sha)
revisionsIn slice logged =
    Slice.revisionsIn
        slice
        (spansOf logged)
        (mapMaybe (spanHead . editOf . (.event)) (toList logged))
  where
    spanHead = \case
        SpanHead ended head' -> Just (ended, head')
        Slot _ -> Nothing
        NoEdit -> Nothing

-- | What an event tells the facts here.
data Edit
    = Slot SlotEdit
    | -- | The commit a span's checkout was at as it ended.
      SpanHead SpanId Sha
    | NoEdit

-- | Each event is spelled, so a new one says here whether a fact reads it.
editOf :: Event -> Edit
editOf = \case
    Started {} -> NoEdit
    Extended {} -> NoEdit
    Gapped {} -> NoEdit
    Took {} -> NoEdit
    Stopped {} -> NoEdit
    Reopened {} -> NoEdit
    Asked {} -> NoEdit
    RetaggedSecurity {} -> NoEdit
    RuledOn {} -> NoEdit
    Forwarded {} -> NoEdit
    Answered {} -> NoEdit
    QuestionParked {} -> NoEdit
    Overridden {} -> NoEdit
    Refused {} -> NoEdit
    Spawning {} -> NoEdit
    Spawned {} -> NoEdit
    Resumed {} -> NoEdit
    HandedBack {} -> NoEdit
    TaskMoved {} -> NoEdit
    Held {} -> NoEdit
    ActedOn {} -> NoEdit
    TaskAdded {} -> NoEdit
    TaskChanged {} -> NoEdit
    TaskDropped {} -> NoEdit
    Restarted -> NoEdit
    WorkerHandedBack {} -> NoEdit
    AgentEnded {} -> NoEdit
    Gone {} -> NoEdit
    Voided {} -> NoEdit
    WorktreeMoved {} -> NoEdit
    ArtifactLogged {} -> NoEdit
    Noted {} -> NoEdit
    Retiered {} -> NoEdit
    HandedOver {} -> NoEdit
    SessionStarted {} -> NoEdit
    GapMoved {} -> NoEdit
    GapSourced {} -> NoEdit
    GapSame {} -> NoEdit
    SpanStarted {} -> NoEdit
    SpanEnded ended _ _ (Just head') -> SpanHead ended head'
    SpanEnded _ _ _ Nothing -> NoEdit
    SpanBound {} -> NoEdit
    EpicMoved {} -> NoEdit
    TaskHead {} -> NoEdit
    TaskBaseChanged {} -> NoEdit
    Instructed {} -> NoEdit
    Launched {} -> NoEdit
    UserNeeded {} -> NoEdit
    UserNeededDone {} -> NoEdit
    StopgapSet {} -> NoEdit
    StopgapUnset {} -> NoEdit
    SliceAdded {} -> NoEdit
    SliceChanged {} -> NoEdit
    SliceDropped {} -> NoEdit
    SliceMoved {} -> NoEdit
    RequirementAdded {} -> NoEdit
    RequirementChanged {} -> NoEdit
    RequirementDropped {} -> NoEdit
    FedBack {} -> NoEdit
    ReviewerPlanted placed -> Slot (PlantSlot placed)
    ReviewerDropped slot -> Slot (DropSlot slot)
    ReviewerMoved {} -> NoEdit
    ReviewGathered {} -> NoEdit
    CausesListed {} -> NoEdit
    CauseOwned {} -> NoEdit
    ShardPlanned {} -> NoEdit
    ShardDropped {} -> NoEdit
    FileDeferred {} -> NoEdit
    FileReviewed {} -> NoEdit
    FindingRaised {} -> NoEdit
    FindingTriaged {} -> NoEdit
    FindingVerified {} -> NoEdit
    VerifierPlanted {} -> NoEdit
    VerifiersPastCap {} -> NoEdit
    ConcernDropped {} -> NoEdit
    RequirementJudged {} -> NoEdit
    Observed {} -> NoEdit
    SelfResumed {} -> NoEdit
    Chief {} -> NoEdit
    Roadmap {} -> NoEdit
