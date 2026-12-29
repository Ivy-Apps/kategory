{- | A verifier's verdict on one kept finding. SARIF 2.1.0 is the reference
vocabulary: a 'Quote' is a region's snippet, a 'Reach' a code flow.
-}
module Facts.Review.Data.Stored.Verification (
    Verification (..),
    VerificationCase (..),
    verificationCase,
    verificationCaseText,
    FixVerdict (..),
    FixVerdictCase (..),
    fixVerdictCase,
    fixVerdictCaseText,
    Evidence (..),
    VerdictReason (..),
    Reach (..),
    VerifierGroup (..),
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Facts.Review.Data.Stored.Finding (Location, Severity (..))
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (Line, Path)
import Shared.Stored.Quote (Quote (..))
import Shared.Stored.StepArtifact (NonBlank)

{- | What a verifier found. The severity is its own; a change from triage's
is derived by comparing the two, never stored.
-}
data Verification
    = -- | The finding holds, at this severity, shown by this evidence.
      Proven Severity Evidence (Maybe Reach) FixVerdict
    | -- | The verifier could not show it holds or not.
      Unproven VerdictReason
    | -- | The finding is wrong, as this evidence shows.
      Disproven VerdictReason Evidence
    deriving stock (Eq, Show)

-- | A 'Verification''s case alone, without its data.
data VerificationCase = ProvenCase | UnprovenCase | DisprovenCase
    deriving stock (Eq, Ord, Show, Enum, Bounded)

verificationCase :: Verification -> VerificationCase
verificationCase = \case
    Proven {} -> ProvenCase
    Unproven _ -> UnprovenCase
    Disproven _ _ -> DisprovenCase

-- | As the log spells it: @proven@.
verificationCaseText :: VerificationCase -> Text
verificationCaseText = \case
    ProvenCase -> "proven"
    UnprovenCase -> "unproven"
    DisprovenCase -> "disproven"

-- | The verifier's word on the reviewer's suggested fix.
data FixVerdict = FixKept | FixImproved NonBlank | FixDropped VerdictReason
    deriving stock (Eq, Show)

-- | A 'FixVerdict''s case alone, without its data.
data FixVerdictCase = FixKeptCase | FixImprovedCase | FixDroppedCase
    deriving stock (Eq, Show, Enum, Bounded)

fixVerdictCase :: FixVerdict -> FixVerdictCase
fixVerdictCase = \case
    FixKept -> FixKeptCase
    FixImproved _ -> FixImprovedCase
    FixDropped _ -> FixDroppedCase

-- | As the log spells it: @kept@.
fixVerdictCaseText :: FixVerdictCase -> Text
fixVerdictCaseText = \case
    FixKeptCase -> "kept"
    FixImprovedCase -> "improved"
    FixDroppedCase -> "dropped"

{- | One line of a file and a quote that must stand on it. The file is read
at head, or at base when the diff deleted it.
-}
data Evidence = Evidence {path :: Path, line :: Line, quote :: Quote}
    deriving stock (Eq, Show)

newtype VerdictReason = VerdictReason NonBlank
    deriving stock (Eq, Show)

-- | How input reaches the flagged line: the entry point first, the flagged line last. Not quote-checked.
newtype Reach = Reach (NonEmpty Location)
    deriving stock (Eq, Show)

{- | A verifier group's number in its run, from 1: the kernel numbers each
group past every one planted before, so no number comes back.
-}
newtype VerifierGroup = VerifierGroup Natural
    deriving stock (Eq, Ord, Show)
