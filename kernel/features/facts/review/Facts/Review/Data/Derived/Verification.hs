{-# LANGUAGE PatternSynonyms #-}

{- | Where a finding stands on its way to a verdict, how the posted review
treats it, and the cap that bound its severity.
-}
module Facts.Review.Data.Derived.Verification (
    GroupStanding (..),
    Checking (..),
    Unchecked (..),
    Treatment (..),
    Proof (..),
    Dropped (..),
    Unverdicted (..),
    CapSource (..),
    Capped (Uncapped, CappedBy),
    bindingCap,
) where

import Data.Semigroup (Arg (..), Min (..))
import Facts.Review.Data.Stored.Finding (Blocking, Severity)
import Facts.Review.Data.Stored.Verification (
    Evidence,
    Reach,
    Verification,
 )

-- | Where a verifier group stands: still working, done, or never run as the cap was spent.
data GroupStanding = Open | GroupSettled | GroupPastCap
    deriving stock (Eq, Show, Enum, Bounded)

-- | Whether a finding has a verdict, will get one, or never will, and why.
data Checking = Pending | NotChecked Unchecked | Checked Verification
    deriving stock (Eq, Show)

{- | Why a finding never gets a verdict: its group's verifier settled with
none for it, or the cap was spent before any verifier ran on it.
-}
data Unchecked = VerifierGaveNone | NoVerifierRan
    deriving stock (Eq, Show, Enum, Bounded)

{- | How the posted review treats a kept finding, from its checking: the
one carrier of the severity it shows. Proof before blocking: only the
counted cases reach the merge verdict.
-}
data Treatment
    = {- | Proven, at the verifier's severity as the caps left it ('Capped'), by
      its evidence, and what it proves.
      -}
      Counts Severity Capped Evidence Proof
    | -- | Not checked yet, at triage's severity.
      CountsPending Severity
    | -- | Never checked, at triage's severity, and why.
      CountsUnchecked Severity Unchecked
    | -- | An Unproven Blocker or Major: shown, flagged, never blocking.
      Flagged Blocking
    | -- | Out of the findings the review posts, and why.
      Collapsed Dropped
    deriving stock (Eq, Show)

{- | What a counted finding's verdict proves: the finding as flagged, or a
pr-review's Potential finding with the reach where its assumption holds.
-}
data Proof = ProvenConfirmed | ProvenPotential Reach
    deriving stock (Eq, Show)

{- | Why a kept finding collapses, and the severity it shows at, so every
'Treatment' shows one ('Facts.Review.Logic.Verification.shownSeverity'): triage's for an Unproven or
Disproven one. An unsettled one, which no verifier gave a verdict in a
pr-review, shows triage's under the caps of its own facts ('Facts.Review.Logic.Clamp.clamp'), and
whether a verifier may still give one.
-}
data Dropped
    = DroppedUnproven Severity
    | DroppedDisproven Severity
    | DroppedUnsettled Severity Unverdicted
    deriving stock (Eq, Show)

-- | Why a pr-review finding has no verdict: one may still come, or none ever will, and why.
data Unverdicted = AwaitingVerdict | NoVerdict Unchecked
    deriving stock (Eq, Show)

-- | Which of a finding's facts set the cap that bound it.
data CapSource
    = -- | Every location is test code: no build ships it.
      ByTestCode
    | -- | The exposure the reviewer stated, or none.
      ByExposure
    | -- | The category: a requirement or a written rule.
      ByCategory
    deriving stock (Eq, Show, Enum, Bounded)

{- | Whether a cap bound the reported severity, and if so the one that did and
the severity it left. A cap at or above the reported severity binds nothing,
so only 'bindingCap' builds a bound one: 'CappedBy' only reads it back.
-}
data Capped = Uncapped | Bound CapSource Severity
    deriving stock (Eq, Show)

-- | The source of the cap that bound the reported severity, and the severity, below it, it left.
pattern CappedBy :: CapSource -> Severity -> Capped
pattern CappedBy source severity <- Bound source severity

{-# COMPLETE Uncapped, CappedBy #-}

{- | The lowest cap below the reported severity, and its source. The rows'
order never changes the severity; of two caps at the same severity the first
row wins. No row is no cap: a 'Blocker' one, binding nothing.
-}
bindingCap :: Severity -> [(Severity, CapSource)] -> Capped
bindingCap reported rows = case foldMap binding rows of
    Nothing -> Uncapped
    Just (Min (Arg severity source)) -> Bound source severity
  where
    binding (severity, source)
        | severity < reported = Just (Min (Arg severity source))
        | otherwise = Nothing
