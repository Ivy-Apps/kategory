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
    Event (
        ReviewerDropped,
        ReviewerPlanted,
        SpanEnded,
        VerifierPlanted,
        VerifiersPastCap
    ),
    spansOf,
 )
import Shared.Stored.Id (SliceId)
import Shared.Stored.StepArtifact (Sha)

slotEvent :: SlotEdit -> Event
slotEvent = \case
    PlantSlot placed -> ReviewerPlanted placed
    DropSlot slot -> ReviewerDropped slot

-- | The edits of the plan's slots among these events.
slotEdits :: [Event] -> [SlotEdit]
slotEdits = mapMaybe $ \case
    ReviewerPlanted placed -> Just (PlantSlot placed)
    ReviewerDropped slot -> Just (DropSlot slot)
    _ -> Nothing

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
        [ (ended, head')
        | line <- toList logged
        , SpanEnded ended _ _ (Just head') <- [line.event]
        ]
