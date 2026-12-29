{- | A triage's decisions as @triage.done@ takes them: every form they have, and
their parser.
-}
module Facts.Review.View.Decision (
    decisionUsage,
    decisionOn,
    noteOn,
    attachNote,
    settledDecision,
) where

import Control.Monad qualified as Monad
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Stored.Finding (
    CategoryCase (..),
    ConcernId,
    DecisionCase (..),
    Discard,
    DropReason,
    DropReasonCase (..),
    FindingId,
    Undecided (..),
    categoryCaseText,
    concernIdText,
    confidenceText,
    decisionCaseText,
    discarding,
    dropReasonCaseText,
    parseConfidence,
    parseSeverity,
    parseUndecided,
    severityName,
    undecidedText,
 )
import Facts.Review.Data.Stored.Finding qualified as Finding
import Facts.Review.View.FixLines (concernDropFlag)
import Shared.Stored.FilePath qualified as Finding (parseLine, parsePath)
import Shared.Stored.Fuel (choices, parseByName)
import Shared.Stored.RequirementId qualified as Requirement (parseRequirementId)
import Shared.Stored.StepArtifact (NonBlank, parseNonBlank)

{- | A decision as @--decide@ takes it after the @=@, every form, one part a
line so each fits an advice line: @<decision>@, then each category's, the
proof word's and each reason's. The triage advice lists them and a refusal
spells them.
-}
decisionUsage :: [Text]
decisionUsage =
    [ "<decision>: " <> Text.intercalate "|" (map decisionForm [minBound .. maxBound])
    , "<category>: " <> Text.intercalate "|" (map categoryForm [minBound .. maxBound])
    , "<proof>: " <> choices confidenceText
    , "<reason>: "
        <> Text.intercalate "|" (map dropForm [minBound .. maxBound])
        <> ", "
        <> Text.intercalate
            " and "
            [dropReasonCaseText r | r <- [minBound .. maxBound], not (discarding r)]
        <> " only on an earlier round's finding"
    ]
  where
    decisionForm decision =
        decisionCaseText decision <> ":" <> case decision of
            KeptCase -> "<" <> choices severityName <> ">:<category>"
            DroppedCase -> "<reason>"

-- | A category as a keep takes it after its severity: @bug:<proof>@.
categoryForm :: CategoryCase -> Text
categoryForm category =
    categoryCaseText category <> case category of
        BugCase -> proof
        SecurityCase -> proof <> "[:CWE-<number>]"
        DataIntegrityCase -> proof
        RequirementCase -> ":R<number>"
        PerformanceCase -> ""
        DesignCase -> ""
        RuleCase -> ":<path>"
        TestsCase -> ""
        OtherCase -> ""
  where
    proof = ":<proof>"

-- | A drop reason as a drop takes it after @dropped:@: @false_positive:<path>:<line>@.
dropForm :: DropReasonCase -> Text
dropForm reason =
    dropReasonCaseText reason <> case reason of
        DuplicateCase -> ":<finding-id>"
        FalsePositiveCase -> ":<path>:<line>"
        OutsideDiffCase -> ""
        DisputedCase -> ":<text>"
        FixedCase -> ""
        RefutedCase -> ""

{- | A decision as @--decide@ takes it after the @=@, or 'Nothing'. The
reason's own text may hold colons: a dispute's is the rest whole.
-}
parseDecision :: Text -> Maybe Finding.Decision
parseDecision raw =
    caseNamed decisionCaseText raw >>= \(decision, rest) -> case decision of
        KeptCase -> do
            (severity, category) <- Text.breakOn ":" <$> Text.stripPrefix ":" rest
            Finding.Kept
                <$> parseSeverity severity
                <*> (Text.stripPrefix ":" category >>= parseCategory)
        DroppedCase -> Finding.Dropped <$> (Text.stripPrefix ":" rest >>= parseDropReason)

-- | A category as a keep takes it after its severity: @bug:potential@.
parseCategory :: Text -> Maybe Finding.Category
parseCategory raw =
    caseNamed categoryCaseText raw >>= \(category, rest) -> case category of
        BugCase -> Finding.Bug <$> (parseConfidence =<< Text.stripPrefix ":" rest)
        SecurityCase -> do
            (level, cwe) <- Text.breakOn ":" <$> Text.stripPrefix ":" rest
            Finding.Security
                <$> parseConfidence level
                <*> if Text.null cwe
                    then Just Nothing
                    else Just <$> (Text.stripPrefix ":" cwe >>= Finding.parseCweId)
        DataIntegrityCase ->
            Finding.DataIntegrity <$> (parseConfidence =<< Text.stripPrefix ":" rest)
        RequirementCase ->
            Finding.Requirement
                <$> (Requirement.parseRequirementId =<< Text.stripPrefix ":" rest)
        PerformanceCase -> Finding.Performance <$ noData rest
        DesignCase -> Finding.Design <$ noData rest
        RuleCase -> Finding.Rule <$> (Finding.parsePath =<< Text.stripPrefix ":" rest)
        TestsCase -> Finding.TestGap <$ noData rest
        OtherCase -> Finding.Other <$ noData rest

-- | A drop reason as it follows @dropped:@.
parseDropReason :: Text -> Maybe DropReason
parseDropReason raw =
    caseNamed dropReasonCaseText raw >>= \(reason, rest) -> case reason of
        DuplicateCase ->
            discarded
                (Finding.Duplicate <$> (Finding.parseFindingId =<< Text.stripPrefix ":" rest))
        FalsePositiveCase -> discarded $ do
            (path, line) <- Text.breakOn ":" <$> Text.stripPrefix ":" rest
            Finding.FalsePositive
                <$> Finding.parsePath path
                <*> (Text.stripPrefix ":" line >>= Finding.parseLine)
        OutsideDiffCase -> discarded (Finding.OutsideDiff <$ noData rest)
        DisputedCase ->
            discarded (Finding.Disputed <$> (parseNonBlank =<< Text.stripPrefix ":" rest))
        FixedCase -> Finding.Fixed <$ noData rest
        RefutedCase -> Finding.Refuted <$ noData rest
  where
    discarded = fmap (\why -> Finding.Discarded (Finding.Discard why Nothing))

{- | A form's case, named before its first colon, and the rest after the
name: empty, or a colon and the case's data.
-}
caseNamed :: (Bounded a, Enum a) => (a -> Text) -> Text -> Maybe (a, Text)
caseNamed name raw =
    let (word, rest) = Text.breakOn ":" raw
     in (,rest) <$> parseByName name word

-- | A case that takes no data has nothing after its name.
noData :: Text -> Maybe ()
noData = Monad.guard . Text.null

{- | A finding's or a concern's decision. A wrong one is refused with every
form, the lines the triage advice lists.
-}
decisionOn :: Text -> Either Text (Undecided, Finding.Decision)
decisionOn raw = case Text.breakOn "=" raw of
    (undecided, decision)
        | Just target <- parseUndecided undecided
        , Just call <- Text.stripPrefix "=" decision ->
            maybe
                (Left (Text.intercalate "; " ((call <> " is not a <decision>") : decisionUsage)))
                (Right . (target,))
                (parseDecision call)
    _ -> Left (raw <> " is not <finding-id>=<decision>")

noteOn :: Text -> Either Text (Undecided, NonBlank)
noteOn raw = case Text.breakOn "=" raw of
    (undecided, text)
        | Just target <- parseUndecided undecided
        , Just note <- parseNonBlank =<< Text.stripPrefix "=" text ->
            Right (target, note)
    _ -> Left (raw <> " is not <finding-id>=<why>, the why one non-blank line")

-- | The note joins each discard of its id in this call, which has none yet: one note per id.
attachNote ::
    [(Undecided, Finding.Decision)] ->
    (Undecided, NonBlank) ->
    Either Text [(Undecided, Finding.Decision)]
attachNote decided (target, note) =
    case [ discard
         | (on, Finding.Dropped (Finding.Discarded discard)) <- decided
         , on == target
         ] of
        [] ->
            Left
                ( undecidedText target
                    <> " is not discarded in this call: a --note goes with --decide "
                    <> undecidedText target
                    <> "=dropped:<reason>, one of "
                    <> discardForms
                )
        discards
            | any (isJust . (.note)) discards ->
                Left (undecidedText target <> " has a --note already: one per id")
            | otherwise ->
                Right [(on, if on == target then noted d else d) | (on, d) <- decided]
  where
    noted = \case
        Finding.Dropped (Finding.Discarded discard) ->
            Finding.Dropped (Finding.Discarded (Finding.Discard discard.reason (Just note)))
        Finding.Dropped Finding.Fixed -> Finding.Dropped Finding.Fixed
        Finding.Dropped Finding.Refuted -> Finding.Dropped Finding.Refuted
        Finding.Kept severity category -> Finding.Kept severity category

-- | A finding's decision, or the discard a concern is dropped with: a concern is never kept.
settledDecision ::
    (Undecided, Finding.Decision) ->
    Either Text (Either (FindingId, Finding.Decision) (ConcernId, Discard))
settledDecision (target, decision) = case target of
    OnFinding fid -> Right (Left (fid, decision))
    OnConcern cid -> case Finding.parseNewDecision decision of
        Just (Finding.Reject discard) -> Right (Right (cid, discard))
        Just (Finding.KeepNew _ _) -> Left (concernOnly cid)
        Nothing -> Left (concernOnly cid)
  where
    concernOnly cid =
        concernIdText cid
            <> " is a concern: raise findings from it with state concern raise, or drop it with "
            <> concernDropFlag (concernIdText cid) "<reason>"
            <> ", one of "
            <> discardForms

-- | Every reason that discards, as a drop takes it.
discardForms :: Text
discardForms = Text.intercalate "|" [dropForm r | r <- [minBound .. maxBound], discarding r]
