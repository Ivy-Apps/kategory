{- | What a fact asks to change, as the events the run logs for it, and back:
the facts name no 'Event'.
-}
module Run.Edits (slotEvent, slotEdits, groupEvent, spanHeads) where

import Data.Maybe (mapMaybe)
import Engine.Run.Stored.Event (EngineEvent (..))
import Facts.Feedback.Api (FeedbackEvent (..))
import Facts.Gaps.Api (GapEvent (..))
import Facts.Notes.Api (NoteEvent (..))
import Facts.Questions.Api (QuestionEvent (..))
import Facts.Requirements.Api (RequirementEvent (..))
import Facts.Review.Api (ReviewEvent (..))
import Facts.Review.Logic.Evolve (SlotEdit (..))
import Facts.Review.Logic.Verifiers (GroupEdit (..))
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Run.Event (Event (..))
import Shared.Stored.Id (SpanId)
import Shared.Stored.StepArtifact (Sha)

slotEvent :: SlotEdit -> Event
slotEvent = \case
    PlantSlot placed -> OfReview (ReviewerPlanted placed)
    DropSlot slot -> OfReview (ReviewerDropped slot)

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
    PlantGroup group findings -> OfReview (VerifierPlanted group findings)
    LeavePastCap findings -> OfReview (VerifiersPastCap findings)

-- | The commit each span's checkout was at as it ended, among these events.
spanHeads :: [Event] -> [(SpanId, Sha)]
spanHeads = mapMaybe $ spanHead . editOf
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
    OfEngine Started {} -> NoEdit
    OfEngine Extended {} -> NoEdit
    OfGap Gapped {} -> NoEdit
    Took {} -> NoEdit
    OfEngine Stopped {} -> NoEdit
    OfEngine Reopened {} -> NoEdit
    OfQuestion Asked {} -> NoEdit
    OfQuestion RetaggedSecurity {} -> NoEdit
    OfQuestion RuledOn {} -> NoEdit
    OfQuestion Forwarded {} -> NoEdit
    OfQuestion Answered {} -> NoEdit
    OfQuestion QuestionParked {} -> NoEdit
    OfEngine Overridden {} -> NoEdit
    OfEngine Refused {} -> NoEdit
    OfWorkgraph Spawning {} -> NoEdit
    OfWorkgraph Spawned {} -> NoEdit
    OfWorkgraph Resumed {} -> NoEdit
    OfWorkgraph HandedBack {} -> NoEdit
    OfWorkgraph TaskMoved {} -> NoEdit
    OfWorkgraph Held {} -> NoEdit
    OfWorkgraph ActedOn {} -> NoEdit
    OfWorkgraph TaskAdded {} -> NoEdit
    OfWorkgraph TaskChanged {} -> NoEdit
    OfWorkgraph TaskDropped {} -> NoEdit
    OfEngine Restarted -> NoEdit
    OfEngine WorkerHandedBack {} -> NoEdit
    OfEngine AgentEnded {} -> NoEdit
    OfWorkgraph Gone {} -> NoEdit
    OfEngine Voided {} -> NoEdit
    OfEngine WorktreeMoved {} -> NoEdit
    OfNote ArtifactLogged {} -> NoEdit
    OfNote Noted {} -> NoEdit
    OfNote Retiered {} -> NoEdit
    HandedOver {} -> NoEdit
    OfEngine SessionStarted {} -> NoEdit
    OfGap GapMoved {} -> NoEdit
    OfGap GapSourced {} -> NoEdit
    OfGap GapSame {} -> NoEdit
    OfEngine SpanStarted {} -> NoEdit
    OfEngine (SpanEnded ended _ _ (Just head')) -> SpanHead ended head'
    OfEngine (SpanEnded _ _ _ Nothing) -> NoEdit
    OfEngine SpanBound {} -> NoEdit
    OfWorkgraph EpicMoved {} -> NoEdit
    OfWorkgraph TaskHead {} -> NoEdit
    OfWorkgraph TaskBaseChanged {} -> NoEdit
    OfNote Instructed {} -> NoEdit
    OfEngine Launched {} -> NoEdit
    OfQuestion UserNeeded {} -> NoEdit
    OfQuestion UserNeededDone {} -> NoEdit
    OfNote StopgapSet {} -> NoEdit
    OfNote StopgapUnset {} -> NoEdit
    OfWorkgraph SliceAdded {} -> NoEdit
    OfWorkgraph SliceChanged {} -> NoEdit
    OfWorkgraph SliceDropped {} -> NoEdit
    OfWorkgraph SliceMoved {} -> NoEdit
    OfRequirement RequirementAdded {} -> NoEdit
    OfRequirement RequirementChanged {} -> NoEdit
    OfRequirement RequirementDropped {} -> NoEdit
    OfFeedback FedBack {} -> NoEdit
    OfReview (ReviewerPlanted placed) -> Slot (PlantSlot placed)
    OfReview (ReviewerDropped slot) -> Slot (DropSlot slot)
    OfReview ReviewerMoved {} -> NoEdit
    OfReview ReviewGathered {} -> NoEdit
    OfReview CausesListed {} -> NoEdit
    OfReview CauseOwned {} -> NoEdit
    OfReview ShardPlanned {} -> NoEdit
    OfReview ShardDropped {} -> NoEdit
    OfReview FileDeferred {} -> NoEdit
    OfReview FileReviewed {} -> NoEdit
    OfReview FindingRaised {} -> NoEdit
    OfReview FindingTriaged {} -> NoEdit
    OfReview FindingVerified {} -> NoEdit
    OfReview VerifierPlanted {} -> NoEdit
    OfReview VerifiersPastCap {} -> NoEdit
    OfReview ConcernDropped {} -> NoEdit
    OfReview RequirementJudged {} -> NoEdit
    Observed {} -> NoEdit
    SelfResumed {} -> NoEdit
    HandedOut {} -> NoEdit
    OfEngine Titled {} -> NoEdit
    Chief {} -> NoEdit
