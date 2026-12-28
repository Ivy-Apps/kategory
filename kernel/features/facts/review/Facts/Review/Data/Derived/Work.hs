{-# LANGUAGE DerivingVia #-}

{- | What a review run's log leaves: its review, and its reviewers and
verifiers as kinds of work ("Engine.Plan.Work").
-}
module Facts.Review.Data.Derived.Work (
    ReviewState (..),
    ReviewerWork,
    VerifierWork,
    VerifierNotes (..),
    VerifyGroup (..),
    SlotEdit (..),
    PastCap (..),
    GroupEdit (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Void (Void)
import Engine.Plan.Work (Work)
import Facts.Review.Data.Derived.ReviewLog (ReviewLog)
import Facts.Review.Data.Stored.Finding (FindingId)
import Facts.Review.Data.Stored.Slot (Placed, Slot)
import Facts.Review.Data.Stored.Verification (VerifierGroup)
import GHC.Generics (Generic, Generically (..))
import Numeric.Natural (Natural)
import Shared.Stored.StepArtifact (NonBlank)

-- | A review as its events leave it ("Facts.Review.Logic.Evolve").
data ReviewState = ReviewState
    { log :: ReviewLog
    , reviewers :: ReviewerWork
    , verifiers :: VerifierWork
    }
    deriving stock (Eq, Show)

-- | No status is recorded of a slot: its lifecycle is its workers'.
type ReviewerWork = Work Slot Placed Void ()

-- | No status is recorded of a group; the notes are 'VerifierNotes'.
type VerifierWork = Work VerifierGroup VerifyGroup Void VerifierNotes

{- | The findings past the cap, and why the kernel rejected each group's
latest hand-back, which its retry's brief gives: none once one is taken.
Only 'Work.empty' combines notes: no two sets of notes ever meet.
-}
data VerifierNotes = VerifierNotes
    { pastCap :: Set FindingId
    , rejected :: Map VerifierGroup NonBlank
    }
    deriving stock (Eq, Generic, Show)
    deriving (Semigroup, Monoid) via Generically VerifierNotes

-- | A verifier group: the kept findings one verifier checks.
data VerifyGroup = VerifyGroup {group :: VerifierGroup, findings :: NonEmpty FindingId}
    deriving stock (Eq, Show)

-- | An edit of the plan's slots, which the run logs as an event.
data SlotEdit = PlantSlot Placed | DropSlot Slot
    deriving stock (Eq, Show)

-- | A plan of this many live slots, past its cap at the run's Fuel.
data PastCap = PastCap {slots :: Natural, cap :: Natural}
    deriving stock (Eq, Show)

-- | An edit of the verifier groups, which the run logs as an event.
data GroupEdit
    = PlantGroup VerifierGroup (NonEmpty FindingId)
    | LeavePastCap (NonEmpty FindingId)
    deriving stock (Eq, Show)
