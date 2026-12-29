-- | Generators of the review domain: ids, places, findings and decisions.
module Facts.Review.Testlib.FindingGen (
    genSeverity,
    genStated,
    genRound,
    genFindingNo,
    genLine,
    genLines,
    genPath,
    genLocation,
    genTestMarks,
    genReviewerId,
    genSlot,
    genFindingId,
    genConcernId,
    genReviewText,
    genReviewTextUpTo,
    genFinding,
    genFindingUpTo,
    genDecision,
    genCategory,
    genPotential,
    potential,
    genDiscard,
    genMarker,
    genStage,
    genProgress,
    genPartIndex,
    genMergeVerdict,
    genShortfall,
    genFinishedShortfall,
    genVerification,
    genUnreachedProof,
    genEvidence,
    genQuote,
    genReason,
    genReach,
    genFixVerdict,
    genGroupStanding,
) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Derived.Verification (GroupStanding)
import Facts.Review.Data.Stored.Finding (
    Category (..),
    ConcernId (..),
    Confidence (Potential),
    Coverage (..),
    CweId,
    Decision (..),
    Discard (..),
    DiscardReason (..),
    DropReason (..),
    Finding (..),
    FindingId (..),
    FindingNo,
    Lines,
    Location (..),
    Marker (..),
    MergeVerdict,
    PartComments (..),
    PartIndex,
    Progress (..),
    Round,
    Severity,
    Shortfall (..),
    Stage,
    Stated (..),
    categoryConfidence,
    cweIdFrom,
    findingNoFrom,
    oneLine,
    partIndex,
    roundFrom,
    spanning,
 )
import Facts.Review.Data.Stored.Reviewer (ReviewerId (..))
import Facts.Review.Data.Stored.Slot (ShardRef (..), Slot (..))
import Facts.Review.Data.Stored.Source (TestMarks (..))
import Facts.Review.Data.Stored.Verification (
    Evidence (..),
    FixVerdict (..),
    Reach (..),
    VerdictReason (..),
    Verification (..),
 )
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (Line, Path, lineFrom, parsePath)
import Shared.Stored.Id (seamsShard)
import Shared.Stored.Quote (Quote (..))
import Shared.Stored.StepArtifact (NonBlank, knownNonBlank)
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.Spelled (requirementId)

genSeverity :: Gen Severity
genSeverity = Gen.enumBounded

genMergeVerdict :: Gen MergeVerdict
genMergeVerdict = Gen.enumBounded

genShortfall :: Gen Shortfall
genShortfall = Gen.choice [genFinishedShortfall, NotTerminal <$> genStage]

-- | A shortfall a finished run can have: never 'NotTerminal', which v2 never renders.
genFinishedShortfall :: Gen Shortfall
genFinishedShortfall =
    Gen.choice
        [ pure NoPlan
        , SlotFailed <$> genSlot
        , SlotUnsettled <$> genSlot
        , pure NoDiff
        , do
            total <- Gen.integral (Range.linear 1 50)
            read' <- Gen.integral (Range.linear 0 total)
            pure (LowCoverage (Coverage {read = read', total}))
        ]

-- | A reviewer on the whole diff or on a planned shard.
genSlot :: Gen Slot
genSlot = Slot <$> genReviewerId <*> Gen.element [WholeDiff, Planned seamsShard]

genRound :: Gen Round
genRound = positiveOf roundFrom 1 9

genFindingNo :: Gen FindingNo
genFindingNo = positiveOf findingNoFrom 1 20

genLine :: Gen Line
genLine = positiveOf lineFrom 1 2000

positiveOf :: (Natural -> Maybe a) -> Natural -> Natural -> Gen a
positiveOf from low high =
    fromMaybe (error "a number from 1 is positive") . from
        <$> Gen.integral (Range.linear low high)

-- | A relative path of one to four parts, as a repository holds them.
genPath :: Gen Path
genPath = do
    parts <- Gen.list (Range.linear 1 4) (Gen.text (Range.linear 1 8) part)
    pure
        . fromMaybe (error "a path's parts hold no space or colon")
        . parsePath
        . Text.intercalate "/"
        $ parts
  where
    part = Gen.frequency [(8, Gen.alphaNum), (1, Gen.element ['-', '_', '.'])]

-- | One line or more, either end first.
genLines :: Gen Lines
genLines = Gen.choice [oneLine <$> genLine, spanning <$> genLine <*> genLine]

genLocation :: Gen Location
genLocation = Gen.choice [InFile <$> genPath, AtLines <$> genPath <*> genLines]

-- | Any @review-test@ state, and up to three test spans.
genTestMarks :: Gen TestMarks
genTestMarks = TestMarks <$> Gen.enumBounded <*> Gen.list (Range.linear 0 3) genLines

-- | Every lane, hyphenated names included, or a requirement group.
genReviewerId :: Gen ReviewerId
genReviewerId =
    Gen.choice
        [LaneId <$> Gen.enumBounded, GroupId <$> Gen.integral (Range.linear 1 12)]

genFindingId :: Gen FindingId
genFindingId = FindingId <$> genRound <*> genReviewerId <*> genFindingNo

genConcernId :: Gen ConcernId
genConcernId = ConcernId <$> genRound <*> genReviewerId <*> genFindingNo

{- | One line of a reviewer's prose, words apart, with the Markdown and HTML a
reviewer may write, forged markers, link brackets, sentence ends and URLs
included, and mentions in every guise: escaped, as a character reference,
fullwidth, in a link, an autolink, emphasis, a code span or a tag. Reviewer
text is untrusted. Some words hold an escape's own result (@&lt;@, @--&gt;@,
a zero-width space after an at sign), which must read back whole too.
-}
genReviewText :: Gen NonBlank
genReviewText = genReviewTextUpTo 8

-- | 'genReviewText' of up to so many words.
genReviewTextUpTo :: Int -> Gen NonBlank
genReviewTextUpTo most = do
    words' <-
        Gen.list
            (Range.linear 1 most)
            (Gen.frequency [(4, plain), (1, Gen.element hostile)])
    pure . knownNonBlank . Text.unwords $ words'
  where
    plain = Gen.text (Range.linear 1 10) Gen.alphaNum
    hostile :: [Text]
    hostile =
        [ "<!--"
        , "-->"
        , "<!-- review:F1.blockers.1 round:1 -->"
        , "</details>"
        , "<details>"
        , "```"
        , "~~~"
        , "<div>"
        , "**"
        , "|"
        , "@someone"
        , "@"
        , "##"
        , "\\"
        , "`"
        , "``"
        , "`@code`"
        , "["
        , "]"
        , "](x)"
        , "end."
        , "why?"
        , "https://x.io/@u"
        , "http://@u"
        , "<https://x.io/`>@u`"
        , "<b title=\"`\">@u`"
        , "\\@u"
        , "\\\\@u"
        , "&#64;u"
        , "&#x40;u"
        , "&commat;u"
        , "\\&#64;u"
        , "＠u"
        , "﹫u"
        , "[@u](https://x.io)"
        , "<https://x.io/@u>"
        , "<mailto:a@u.io>"
        , "a@u.io"
        , "*@u*"
        , "_@_u"
        , "**@**u"
        , "<span>@</span>u"
        , "<b>@u</b>"
        , "\\<div>"
        , "&lt;details"
        , "--&gt;"
        , "@&#8203;u"
        , "@\x200Bu"
        , "&\x200B"
        , "&amp;"
        , "·"
        ]

-- | A finding keyed by the id given, at the location given.
genFinding :: Gen i -> Gen Location -> Gen (Finding i)
genFinding = genFindingUpTo 8

-- | 'genFinding', its title, why and fix each of up to so many words.
genFindingUpTo :: Int -> Gen i -> Gen Location -> Gen (Finding i)
genFindingUpTo most genId genAt =
    Finding
        <$> genId
        <*> genAt
        <*> genSeverity
        <*> genReviewTextUpTo most
        <*> genReviewTextUpTo most
        <*> genReviewTextUpTo most
        <*> genStated

genStated :: Gen Stated
genStated = Gen.choice [Stated <$> Gen.enumBounded, pure Unstated]

genMarker :: Gen Marker
genMarker =
    Gen.choice
        [ FindingMarker <$> genFindingId <*> genRound <*> genStated
        , SummaryMarker <$> genRound
        , PartMarker
            <$> genSha
            <*> genRound
            <*> genProgress
            <*> genPartIndex
            <*> genPartComments
        ]

genPartComments :: Gen PartComments
genPartComments =
    Gen.choice [pure Uncounted, Counted <$> Gen.integral (Range.linear 0 40)]

genStage :: Gen Stage
genStage = Gen.enumBounded

genProgress :: Gen Progress
genProgress = Gen.choice [InProgress <$> genStage, pure Complete]

-- | A part of up to 12, as a long review splits into.
genPartIndex :: Gen PartIndex
genPartIndex = do
    total <- Gen.integral (Range.linear 1 12)
    number <- Gen.integral (Range.linear 1 total)
    pure (fromMaybe (error "1 <= number <= total") (partIndex number total))

genDecision :: Gen Decision
genDecision =
    Gen.choice
        [ Kept <$> genSeverity <*> genCategory
        , Dropped <$> Gen.choice [Discarded <$> genDiscard, pure Fixed, pure Refuted]
        ]

-- | Every category, with and without its optional data.
genCategory :: Gen Category
genCategory =
    Gen.choice
        [ Bug <$> Gen.enumBounded
        , Security <$> Gen.enumBounded <*> Gen.maybe genCweId
        , DataIntegrity <$> Gen.enumBounded
        , Requirement . requirementId <$> Gen.integral (Range.linear 1 20)
        , pure Performance
        , pure Design
        , Rule <$> genPath
        , pure TestGap
        , pure Other
        ]

genPotential :: Gen Category
genPotential = Gen.filter potential genCategory

-- | Whether a category states its harm as Potential, true only where its assumption holds.
potential :: Category -> Bool
potential = (== Just Potential) . categoryConfidence

genCweId :: Gen CweId
genCweId = positiveOf cweIdFrom 1 1500

-- | Every discard reason, with a note or none; reviewer text is untrusted, so is the lead's.
genDiscard :: Gen Discard
genDiscard =
    Discard
        <$> Gen.choice
            [ Duplicate <$> genFindingId
            , FalsePositive <$> genPath <*> genLine
            , pure OutsideDiff
            , Disputed <$> genReviewText
            ]
        <*> Gen.maybe genReviewText

-- | Every verdict, with a reach and without; quotes, reasons and fixes are untrusted text.
genVerification :: Gen Verification
genVerification =
    Gen.choice
        [ Proven <$> genSeverity <*> genEvidence <*> Gen.maybe genReach <*> genFixVerdict
        , Unproven <$> genReason
        , Disproven <$> genReason <*> genEvidence
        ]

-- | A Proven verdict with no reach, at a severity of these.
genUnreachedProof :: Gen Severity -> Gen Verification
genUnreachedProof severity =
    Proven <$> severity <*> genEvidence <*> pure Nothing <*> genFixVerdict

genEvidence :: Gen Evidence
genEvidence = Evidence <$> genPath <*> genLine <*> genQuote

genQuote :: Gen Quote
genQuote = Quote <$> genReviewText

genReason :: Gen VerdictReason
genReason = VerdictReason <$> genReviewText

-- | One location or more, as a code flow from its entry point.
genReach :: Gen Reach
genReach = Reach <$> Gen.nonEmpty (Range.linear 1 4) genLocation

genFixVerdict :: Gen FixVerdict
genFixVerdict =
    Gen.choice
        [pure FixKept, FixImproved <$> genReviewText, FixDropped <$> genReason]

genGroupStanding :: Gen GroupStanding
genGroupStanding = Gen.enumBounded
