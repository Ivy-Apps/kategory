{-# LANGUAGE DerivingVia #-}

-- | A review run's reviewers and verifiers as kinds of work ("Engine.Plan.Work").
module Facts.Review.Data.Derived.Work (
    ReviewerWork,
    VerifierWork,
    VerifierNotes (..),
    VerifyGroup (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Void (Void)
import Engine.Plan.Work (Work)
import Facts.Review.Data.Stored.Finding (FindingId)
import Facts.Review.Data.Stored.Slot (Placed, Slot)
import Facts.Review.Data.Stored.Verification (VerifierGroup)
import GHC.Generics (Generic, Generically (..))
import Shared.Stored.StepArtifact (NonBlank)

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
