{- | Whether a kept finding has a verdict yet, and how the posted review treats
it. The rules that refuse a verdict are in "Facts.Review.Logic.Decide".
-}
module Facts.Review.Logic.Verification (
    evidenceOf,
    evidenceLocation,
    quoteText,
    quotes,
    checking,
    stageOf,
    treatment,
    prTreatment,
    countedSeverity,
    shownSeverity,

    -- * For task owners: import these from their home, then drop them here
    GroupStanding (..),
    Checking (..),
    Unchecked (..),
    Treatment (..),
    Proof (..),
    Dropped (..),
    Unverdicted (..),
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Derived.Verification (
    Capped (Uncapped),
    Checking (..),
    Dropped (..),
    GroupStanding (..),
    Proof (..),
    Treatment (..),
    Unchecked (..),
    Unverdicted (..),
 )
import Facts.Review.Data.Stored.Finding (
    Blocking (..),
    Category,
    Confidence (..),
    FindingId,
    Location,
    Severity (..),
    Stage (..),
    Stated,
    atLine,
    blocking,
    categoryConfidence,
 )
import Facts.Review.Data.Stored.Verification (
    Evidence (..),
    Verification (..),
 )
import Facts.Review.Logic.Clamp (capped, cappedSeverity, clamp)
import Facts.Review.Logic.TestCode (Code)
import Shared.Stored.Quote (Quote (..))
import Shared.Stored.StepArtifact (nonBlankText)

-- | The evidence a verdict quotes: none for an 'Unproven' one.
evidenceOf :: Verification -> Maybe Evidence
evidenceOf = \case
    Proven _ evidence _ _ -> Just evidence
    Unproven _ -> Nothing
    Disproven _ evidence -> Just evidence

evidenceLocation :: Evidence -> Location
evidenceLocation evidence = atLine evidence.path evidence.line

{- | A finding's checking, from the latest verdict per finding and the
standing of the one verifier group each grouped finding sits in. A verdict
wins whatever its group's standing. A finding in no group yet still waits
for one.
-}
checking ::
    Map FindingId Verification ->
    Map FindingId GroupStanding ->
    FindingId ->
    Checking
checking verdicts standings findingId = case Map.lookup findingId verdicts of
    Just verification -> Checked verification
    Nothing -> maybe Pending unverified (Map.lookup findingId standings)
  where
    unverified = \case
        Open -> Pending
        Settled -> NotChecked VerifierGaveNone
        PastCap -> NotChecked NoVerifierRan

{- | How far a review got: untriaged without the lead's judgement, verified
once no kept finding is still 'Pending' ('checking'), else triaged. A
finding never checked as its group settled or passed the cap counts as
settled. Takes the judgement only to see whether there is one.
-}
stageOf ::
    Maybe judgement ->
    Map FindingId GroupStanding ->
    Map FindingId Verification ->
    [FindingId] ->
    Stage
stageOf judgement standings verdicts kept = case (judgement, any pending kept) of
    (Nothing, _) -> Untriaged
    (Just _, True) -> Triaged
    (Just _, False) -> Verified
  where
    pending fid = checking verdicts standings fid == Pending

{- | A kept finding's treatment in an engineer's child review, from triage's
severity and its checking: no cap, and a finding no verifier settled counts.
-}
treatment :: Severity -> Checking -> Treatment
treatment triaged = \case
    Checked (Proven verified evidence _ _) -> Counts verified Uncapped evidence ProvenConfirmed
    Checked (Unproven _) -> case blocking triaged of
        Right severity -> Flagged severity
        Left _ -> Collapsed (DroppedUnproven triaged)
    Checked (Disproven _ _) -> Collapsed (DroppedDisproven triaged)
    NotChecked why -> CountsUnchecked triaged why
    Pending -> CountsPending triaged

{- | A kept finding's treatment in a pr-review: only a Proven one counts, at
the verifier's severity under the caps of the finding's stated exposure,
its category and the code of the reviewer's location and the evidence's. A
Proven Potential one keeps its reach: where its assumption holds. One with
no reach, a verdict an older kernel took before 'Facts.Review.Logic.Decide.verdictRefusal' refused
it, proves nothing, so it collapses as one the verifier gave none for.
Every other one collapses: one no verifier settled at triage's severity
under the same caps, its reviewer's location alone.
-}
prTreatment ::
    (Location -> Code) ->
    Stated ->
    Category ->
    Location ->
    Severity ->
    Checking ->
    Treatment
prTreatment codeOf stated category reviewed triaged = \case
    Checked (Proven verified evidence reach _) ->
        case (categoryConfidence category, reach) of
            (Just Potential, Just held) -> counts (ProvenPotential held)
            (Just Potential, Nothing) -> unsettled (NoVerdict VerifierGaveNone)
            (Just Confirmed, _) -> counts ProvenConfirmed
            (Nothing, _) -> counts ProvenConfirmed
      where
        counts =
            Counts
                verified
                ( capped
                    verified
                    stated
                    category
                    (codeOf <$> reviewed :| [evidenceLocation evidence])
                )
                evidence
    Checked (Unproven _) -> Collapsed (DroppedUnproven triaged)
    Checked (Disproven _ _) -> Collapsed (DroppedDisproven triaged)
    NotChecked why -> unsettled (NoVerdict why)
    Pending -> unsettled AwaitingVerdict
  where
    unsettled =
        Collapsed
            . DroppedUnsettled (clamp triaged stated category (codeOf reviewed :| []))

-- | The severity a treatment adds to the merge verdict: none unless it counts.
countedSeverity :: Treatment -> Maybe Severity
countedSeverity = \case
    Counts severity cap _ _ -> Just (cappedSeverity severity cap)
    CountsPending severity -> Just severity
    CountsUnchecked severity _ -> Just severity
    Flagged _ -> Nothing
    Collapsed _ -> Nothing

-- | The severity a treatment shows the finding at.
shownSeverity :: Treatment -> Severity
shownSeverity = \case
    Counts severity cap _ _ -> cappedSeverity severity cap
    CountsPending severity -> severity
    CountsUnchecked severity _ -> severity
    Flagged BlockingBlocker -> Blocker
    Flagged BlockingMajor -> Major
    Collapsed (DroppedUnproven severity) -> severity
    Collapsed (DroppedDisproven severity) -> severity
    Collapsed (DroppedUnsettled severity _) -> severity

{- | Whether the quote, trimmed, is part of this line. A CRLF file's line keeps
its carriage return, which no quote can hold, so it never stands in the way
and needs no stripping. A quote an agent escaped as a JSON string body, a @"@
written @\\"@, is also taken when its unescaped text is on the line.
-}
quotes :: Quote -> Text -> Bool
quotes quote line = any (`Text.isInfixOf` line) [raw, unescapeJsonQuotes raw]
  where
    raw = quoteText quote

{- | Undoes the two escapes of a JSON string body (RFC 8259 section 7) a
verifier writes around a quote, @\\\\@ and @\\"@, in one left-to-right pass.
Every other backslash stays, so a line's own @\\n@ still matches.
-}
unescapeJsonQuotes :: Text -> Text
unescapeJsonQuotes = Text.pack . go . Text.unpack
  where
    go = \case
        '\\' : '\\' : rest -> '\\' : go rest
        '\\' : '"' : rest -> '"' : go rest
        char : rest -> char : go rest
        [] -> []

-- | The quote with its outer spaces trimmed, as it is matched.
quoteText :: Quote -> Text
quoteText (Quote quote) = Text.strip (nonBlankText quote)
