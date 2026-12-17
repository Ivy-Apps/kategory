{- | A verifier's verdict on one kept finding, whether a finding has one yet,
and the pure rules the kernel refuses a verdict by. SARIF 2.1.0 is the
reference vocabulary: a 'Quote' is a region's snippet, a 'Reach' a code flow.
-}
module State.Review.Verification (
    Verification (..),
    VerificationCase (..),
    verificationCase,
    verificationCaseText,
    evidenceOf,
    FixVerdict (..),
    FixVerdictCase (..),
    fixVerdictCase,
    fixVerdictCaseText,
    Evidence (..),
    Quote (..),
    Reason (..),
    Reach (..),
    VerifierGroup (..),
    GroupStanding (..),
    Checking (..),
    Unchecked (..),
    checking,
    stageOf,
    Treatment (..),
    Blocking (..),
    NonBlocking (..),
    blocking,
    Dropped (..),
    treatment,
    countedSeverity,
    shownSeverity,
    VerifyRefusal (..),
    verdictRefusal,
    quoteRefusal,
    renderRefusal,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import State.Review.Finding (
    Decision (..),
    FindingId,
    Line,
    Location,
    Path,
    Severity (..),
    Stage (..),
    atLine,
    lineAt,
    locationText,
    pathText,
    severityText,
 )
import State.Step.Artifact (NonBlank, nonBlankText)

{- | What a verifier found. The severity is its own; a change from triage's
is derived by comparing the two, never stored.
-}
data Verification
    = -- | The finding holds, at this severity, shown by this evidence.
      Proven Severity Evidence (Maybe Reach) FixVerdict
    | -- | The verifier could not show it holds or not.
      Unproven Reason
    | -- | The finding is wrong, as this evidence shows.
      Disproven Reason Evidence
    deriving stock (Eq, Show)

-- | A 'Verification''s case alone, without its data.
data VerificationCase = ProvenCase | UnprovenCase | DisprovenCase
    deriving stock (Eq, Ord, Show, Enum, Bounded)

verificationCase :: Verification -> VerificationCase
verificationCase = \case
    Proven {} -> ProvenCase
    Unproven _ -> UnprovenCase
    Disproven _ _ -> DisprovenCase

-- | The evidence a verdict quotes: none for an 'Unproven' one.
evidenceOf :: Verification -> Maybe Evidence
evidenceOf = \case
    Proven _ evidence _ _ -> Just evidence
    Unproven _ -> Nothing
    Disproven _ evidence -> Just evidence

-- | As the log spells it: @proven@.
verificationCaseText :: VerificationCase -> Text
verificationCaseText = \case
    ProvenCase -> "proven"
    UnprovenCase -> "unproven"
    DisprovenCase -> "disproven"

-- | The verifier's word on the reviewer's suggested fix.
data FixVerdict = FixKept | FixImproved NonBlank | FixDropped Reason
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

-- | Text the verifier copied from the evidence's line: one line, not blank.
newtype Quote = Quote NonBlank
    deriving stock (Eq, Show)

newtype Reason = Reason NonBlank
    deriving stock (Eq, Show)

-- | How input reaches the flagged line: the entry point first, the flagged line last. Not quote-checked.
newtype Reach = Reach (NonEmpty Location)
    deriving stock (Eq, Show)

{- | A verifier group's number in its run, from 1: the kernel numbers each
group past every one planted before, so no number comes back.
-}
newtype VerifierGroup = VerifierGroup Natural
    deriving stock (Eq, Ord, Show)

-- | Where a verifier group stands: still working, done, or never run as the cap was spent.
data GroupStanding = Open | Settled | PastCap
    deriving stock (Eq, Show, Enum, Bounded)

-- | Whether a finding has a verdict, will get one, or never will, and why.
data Checking = Pending | NotChecked Unchecked | Checked Verification
    deriving stock (Eq, Show)

{- | Why a finding never gets a verdict: its group's verifier settled with
none for it, or the cap was spent before any verifier ran on it.
-}
data Unchecked = VerifierGaveNone | NoVerifierRan
    deriving stock (Eq, Show, Enum, Bounded)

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

{- | How the posted review treats a kept finding, from its checking: the
one carrier of the severity it shows. Proof before blocking: only the two
counted cases reach the merge verdict.
-}
data Treatment
    = -- | Proven, at the verifier's severity, by its evidence.
      Counts Severity Evidence
    | -- | Not checked yet, at triage's severity.
      CountsPending Severity
    | -- | Never checked, at triage's severity, and why.
      CountsUnchecked Severity Unchecked
    | -- | An Unproven Blocker or Major: shown, flagged, never blocking.
      Flagged Blocking
    | -- | Disproven, or an Unproven Minor or Nit: out of the findings the review posts.
      Collapsed Dropped
    deriving stock (Eq, Show)

-- | The severities that would block a merge, had they been proven.
data Blocking = BlockingBlocker | BlockingMajor
    deriving stock (Eq, Show)

-- | The severities that never block a merge.
data NonBlocking = NonBlockingMinor | NonBlockingNit
    deriving stock (Eq, Show)

-- | Whether a severity would block a merge, had it been proven.
blocking :: Severity -> Either NonBlocking Blocking
blocking = \case
    Blocker -> Right BlockingBlocker
    Major -> Right BlockingMajor
    Minor -> Left NonBlockingMinor
    Nit -> Left NonBlockingNit

{- | Why a verdict collapses a kept finding, at triage's severity. A
Disproven one keeps it too, so every 'Treatment' shows one ('shownSeverity').
-}
data Dropped = DroppedUnproven NonBlocking | DroppedDisproven Severity
    deriving stock (Eq, Show)

-- | A kept finding's treatment, from triage's severity and its checking.
treatment :: Severity -> Checking -> Treatment
treatment triaged = \case
    Checked (Proven verified evidence _ _) -> Counts verified evidence
    Checked (Unproven _) -> case triaged of
        Blocker -> Flagged BlockingBlocker
        Major -> Flagged BlockingMajor
        Minor -> Collapsed (DroppedUnproven NonBlockingMinor)
        Nit -> Collapsed (DroppedUnproven NonBlockingNit)
    Checked (Disproven _ _) -> Collapsed (DroppedDisproven triaged)
    NotChecked why -> CountsUnchecked triaged why
    Pending -> CountsPending triaged

-- | The severity a treatment adds to the merge verdict: none unless it counts.
countedSeverity :: Treatment -> Maybe Severity
countedSeverity = \case
    Counts severity _ -> Just severity
    CountsPending severity -> Just severity
    CountsUnchecked severity _ -> Just severity
    Flagged _ -> Nothing
    Collapsed _ -> Nothing

-- | The severity a treatment shows the finding at.
shownSeverity :: Treatment -> Severity
shownSeverity = \case
    Counts severity _ -> severity
    CountsPending severity -> severity
    CountsUnchecked severity _ -> severity
    Flagged BlockingBlocker -> Blocker
    Flagged BlockingMajor -> Major
    Collapsed (DroppedUnproven NonBlockingMinor) -> Minor
    Collapsed (DroppedUnproven NonBlockingNit) -> Nit
    Collapsed (DroppedDisproven severity) -> severity

-- | Why the kernel refuses one verdict.
data VerifyRefusal
    = -- | Triage did not keep the finding.
      NotKept
    | -- | A Proven Major or Blocker with no reach.
      NoReach Severity
    | -- | The quote is not on that line.
      QuoteNotAt Evidence
    | -- | The file is not at head, nor at base when the diff deleted it.
      FileAbsent Evidence
    | -- | The diff deleted the file, and no base commit is known to read it at.
      NoBase Evidence
    deriving stock (Eq, Show)

-- | The refusal a verdict meets from its finding's triage decision alone, before any file is read.
verdictRefusal :: Maybe Decision -> Verification -> Maybe VerifyRefusal
verdictRefusal decision verification = case decision of
    Just (Kept _ _) -> reachRefusal verification
    Just (Dropped _) -> Just NotKept
    Nothing -> Just NotKept

-- | A Proven Major or Blocker must say how input reaches it.
reachRefusal :: Verification -> Maybe VerifyRefusal
reachRefusal = \case
    Proven severity _ Nothing _ -> case severity of
        Nit -> Nothing
        Minor -> Nothing
        Major -> Just (NoReach severity)
        Blocker -> Just (NoReach severity)
    Proven _ _ (Just _) _ -> Nothing
    Unproven _ -> Nothing
    Disproven _ _ -> Nothing

{- | Refused unless the quote, trimmed, is part of the evidence's line among
the file's lines. One line only; a line past the end holds no quote. A
CRLF file's line keeps its carriage return, which no quote can hold, so it
never stands in the way and needs no stripping. A quote a verifier escaped
as a JSON string body, a @"@ written @\\"@, is also taken when its unescaped
text is on the line.
-}
quoteRefusal :: Evidence -> [Text] -> Maybe VerifyRefusal
quoteRefusal evidence fileLines
    | any onLine [quote, unescapeJsonQuotes quote] = Nothing
    | otherwise = Just (QuoteNotAt evidence)
  where
    quote = quoteText evidence.quote
    onLine text = any (text `Text.isInfixOf`) (lineAt evidence.line fileLines)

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

-- | One sentence a verifier reads to fix its verdict.
renderRefusal :: VerifyRefusal -> Text
renderRefusal = \case
    NotKept -> "triage did not keep this finding, so it takes no verdict"
    NoReach severity ->
        "a Proven "
            <> severityText severity
            <> " needs a reach: the locations from an entry point to the flagged line"
    QuoteNotAt evidence ->
        "the quote `"
            <> quoteText evidence.quote
            <> "` is not on "
            <> evidenceAt evidence
    FileAbsent evidence ->
        "no file " <> pathText evidence.path <> " to quote at " <> evidenceAt evidence
    NoBase evidence ->
        "the diff deleted "
            <> pathText evidence.path
            <> ", and no base commit is known to read "
            <> evidenceAt evidence
            <> " at"

evidenceAt :: Evidence -> Text
evidenceAt evidence = locationText (atLine evidence.path evidence.line)
