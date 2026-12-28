-- | The facts' plan edits as the run logs them, for specs that fold events.
module Run.Testlib.EditEvents (slotsPlanted, slotsPastCap, groupsPlanted, groupsReplanted) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Facts.Review.Data.Stored.Finding (Decision, FindingId)
import Facts.Review.Data.Stored.Reviewer (LockedReviewer)
import Facts.Review.Logic.Evolve (PastCap, ReviewerWork)
import Facts.Review.Logic.Evolve qualified as Reviewer
import Facts.Review.Logic.Log (OrderedShard)
import Facts.Review.Logic.Verifiers (VerifierWork)
import Facts.Review.Logic.Verifiers qualified as Verifier
import Run.Edits (groupEvent, slotEdits, slotEvent)
import Run.Event (Event)
import Shared.Stored.Fuel (Fuel)
import Shared.Stored.RequirementId (RequirementId)

-- | 'Reviewer.planting' as events.
slotsPlanted ::
    NonEmpty OrderedShard ->
    [LockedReviewer] ->
    [NonEmpty RequirementId] ->
    ReviewerWork ->
    [Event]
slotsPlanted shards locked groups = map slotEvent . Reviewer.planting shards locked groups

-- | 'Reviewer.pastCap' of the edits these events log.
slotsPastCap :: Fuel -> [Event] -> ReviewerWork -> Maybe PastCap
slotsPastCap fuel = Reviewer.pastCap fuel . slotEdits

-- | 'Verifier.planting' as events.
groupsPlanted :: Fuel -> Map FindingId Decision -> VerifierWork -> [Event]
groupsPlanted fuel decisions = map groupEvent . Verifier.planting fuel decisions

-- | 'Verifier.replanting' as events.
groupsReplanted ::
    Fuel ->
    Map FindingId Decision ->
    Set FindingId ->
    VerifierWork ->
    VerifierWork ->
    [Event]
groupsReplanted fuel decisions verified before =
    map groupEvent . Verifier.replanting fuel decisions verified before
