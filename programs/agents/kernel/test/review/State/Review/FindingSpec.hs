-- | The review domain's laws: the merge verdict's join and the text codecs' round trips.
module State.Review.FindingSpec (spec) where

import Data.Either (isRight)
import Data.List (find)
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as Text
import Hedgehog (Gen, annotate, assert, cover, failure, forAll, tripping, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Review.Finding (
    Coverage (..),
    Exposure (..),
    Finding (..),
    FindingId (..),
    Group (..),
    Line,
    Lines,
    Location (..),
    Marker (..),
    MergeVerdict (..),
    Origin (..),
    PartComments (..),
    Path,
    Progress (..),
    Severity (..),
    Stage (..),
    Stated (..),
    atLine,
    blocking,
    categoryLabel,
    confidenceText,
    cweIdFrom,
    cweIdText,
    enoughCoverage,
    exposureOf,
    exposureText,
    findingIdText,
    fingerprint,
    fingerprintText,
    group,
    lineAt,
    lineText,
    linesEnd,
    linesStart,
    locationPath,
    locationText,
    mergeVerdict,
    oneLine,
    origin,
    parseCategoryLabel,
    parseConfidence,
    parseCweId,
    parseFindingId,
    parseFindingNo,
    parseLine,
    parseLocation,
    parseMarker,
    parsePath,
    parseRound,
    parseSeverity,
    partIndex,
    pathText,
    rangeEnd,
    readLocation,
    renderMarker,
    roundFrom,
    roundText,
    severityText,
    spanning,
    titleKey,
 )
import State.Review.FindingGen (
    genFinding,
    genFindingId,
    genLine,
    genLocation,
    genMarker,
    genMergeVerdict,
    genPath,
    genReviewText,
    genReviewerId,
    genRound,
    genSeverity,
 )
import State.Review.Fixtures (
    findingAt,
    findingId,
    line,
    no,
    path,
    round',
    text,
 )
import State.Review.Reviewer (Lane (..), ReviewerId (..), ruleText)
import State.Step.Artifact (Judgement (..), NonBlank, Sha (..), nonBlankText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Review.Finding" $ do
    describe "blocking" $
        it "blocks exactly at Major and above" . hedgehog $ do
            severity <- forAll genSeverity
            isRight (blocking severity) === (severity >= Major)

    describe "MergeVerdict" $ do
        it "joins associatively" . hedgehog $ do
            (a, b, c) <-
                forAll ((,,) <$> genMergeVerdict <*> genMergeVerdict <*> genMergeVerdict)
            (a <> b) <> c === a <> (b <> c)

        it "joins commutatively and idempotently" . hedgehog $ do
            (a, b) <- forAll ((,) <$> genMergeVerdict <*> genMergeVerdict)
            a <> b === b <> a
            a <> a === a

        it "has Mergeable as its identity" . hedgehog $ do
            a <- forAll genMergeVerdict
            (Mergeable <> a, a <> Mergeable) === (a, a)

        it "is Mergeable with nothing kept and nothing judged" $
            mergeVerdict [] [] `shouldBe` Mergeable

        it "is the worst kept severity's verdict" $
            map (\severity -> mergeVerdict [severity] []) [Nit, Minor, Major, Blocker]
                `shouldBe` [Mergeable, Mergeable, ChangesNeeded, DontMerge]

        it "is at least Changes needed with a requirement Not met" $
            map
                (\severity -> mergeVerdict [severity] [Met, NotMet])
                [Nit, Minor, Major, Blocker]
                `shouldBe` [ChangesNeeded, ChangesNeeded, ChangesNeeded, DontMerge]

        it "takes no verdict from a requirement Met or Unverified" . hedgehog $ do
            kept <- forAll (Gen.list (Range.linear 0 8) genSeverity)
            judged <- forAll (Gen.list (Range.linear 0 4) (Gen.element [Met, Unverified]))
            mergeVerdict kept judged === mergeVerdict kept []

        it "never gets better when a finding is kept" . hedgehog $ do
            kept <- forAll (Gen.list (Range.linear 0 8) genSeverity)
            judged <- forAll genJudgements
            added <- forAll genSeverity
            assert (mergeVerdict (added : kept) judged >= mergeVerdict kept judged)

        it "never gets better when a requirement is judged" . hedgehog $ do
            kept <- forAll (Gen.list (Range.linear 0 8) genSeverity)
            judged <- forAll genJudgements
            added <- forAll Gen.enumBounded
            assert (mergeVerdict kept (added : judged) >= mergeVerdict kept judged)

        it "never gets worse when a finding is dropped or demoted" . hedgehog $ do
            before <- forAll (Gen.list (Range.linear 0 4) genSeverity)
            changed <- forAll genSeverity
            after <- forAll (Gen.list (Range.linear 0 4) genSeverity)
            lower <- forAll (Gen.element [minBound .. changed])
            judged <- forAll genJudgements
            let verdict kept = mergeVerdict kept judged
            assert (verdict (before <> after) <= verdict (before <> [changed] <> after))
            assert
                ( verdict (before <> [lower] <> after)
                    <= verdict (before <> [changed] <> after)
                )

    describe "enoughCoverage" $ do
        -- 70% of each total, rounded up by hand: 4 files need 2.8 read, so 3.
        -- 100 and 101 tell 70% from 69% or 71%, which agree up to 10.
        it "needs at least 70% of the files to review read, rounded up" $ do
            let table =
                    [(0, 0), (1, 1), (2, 2), (3, 3), (4, 3), (5, 4), (6, 5), (7, 5)]
                        <> [(8, 6), (9, 7), (10, 7), (100, 70), (101, 71)]
            map (leastEnoughRead . fst) table `shouldBe` map (Just . snd) table

        it "law: reading one more of the same files never makes enough coverage short"
            . hedgehog
            $ do
                coverage@(Coverage read' total) <- forAll genCoverage
                cover 10 "enough" (enoughCoverage coverage)
                assert
                    ( not (enoughCoverage coverage)
                        || enoughCoverage (Coverage (min total (read' + 1)) total)
                    )

        it "law: one more file read never makes enough coverage short" . hedgehog $ do
            coverage@(Coverage read' total) <- forAll genCoverage
            cover 10 "enough" (enoughCoverage coverage)
            assert
                ( not (enoughCoverage coverage)
                    || enoughCoverage (Coverage (read' + 1) (total + 1))
                )

        it "law: one more file unread never makes short coverage enough" . hedgehog $ do
            coverage@(Coverage read' total) <- forAll genCoverage
            cover 10 "short" (not (enoughCoverage coverage))
            assert
                (enoughCoverage coverage || not (enoughCoverage (Coverage read' (total + 1))))

    describe "Category" $ do
        it "groups correctness, efficiency and evolvability by the category's case" $
            map group [minBound .. maxBound]
                `shouldBe` [ Correctness
                           , Correctness
                           , Correctness
                           , Correctness
                           , Efficiency
                           , Evolvability
                           , Evolvability
                           , Evolvability
                           , Evolvability
                           ]

        it "reads a category's label back as its case" . hedgehog $ do
            category <- forAll Gen.enumBounded
            parseCategoryLabel (categoryLabel category) === Just category

        it "reads no category from a label in another case" $
            parseCategoryLabel "data integrity" `shouldBe` Nothing

        it "reads a CWE id back" . hedgehog $ do
            n <- forAll (Gen.integral (Range.linear 1 2000))
            fmap cweIdText (cweIdFrom n) === Just ("CWE-" <> Text.pack (show n))
            (cweIdFrom n >>= parseCweId . cweIdText) === cweIdFrom n

        it "refuses CWE 0, a leading zero and a bare number" $
            map parseCweId ["CWE-0", "CWE-079", "79"] `shouldBe` [Nothing, Nothing, Nothing]

    describe "codecs" $ do
        it "reads a severity back in any case" . hedgehog $ do
            severity <- forAll genSeverity
            let word = severityText severity
            spelled <- forAll (Gen.element [word, Text.toLower word, Text.toUpper word])
            parseSeverity spelled === Just severity

        it "reads no severity from a part of the word" $
            parseSeverity "maj" `shouldBe` Nothing

        it
            "reads an Exposure in any case, through the markdown and punctuation around it"
            . hedgehog
            $ do
                exposure <- forAll Gen.enumBounded
                let word = exposureText exposure
                spelled <- forAll (Gen.element [word, Text.toLower word, Text.toUpper word])
                before <- forAll genWrapper
                after <- forAll genWrapper
                exposureOf (before <> spelled <> after) === Just exposure

        it "reads an Exposure only from a text that holds its name" . hedgehog $ do
            junk <- forAll (Gen.text (Range.linear 0 24) Gen.unicode)
            case exposureOf junk of
                Just exposure ->
                    assert (Text.toLower (exposureText exposure) `Text.isInfixOf` Text.toLower junk)
                Nothing -> pure ()

        it "reads no Exposure from a synonym, a part, a phrase or nothing" $
            map exposureOf ["public", "Store", "Stored data", "**", ""]
                `shouldBe` replicate 5 Nothing

        it "reads a confidence back in any case" . hedgehog $ do
            confidence <- forAll Gen.enumBounded
            let word = confidenceText confidence
            spelled <- forAll (Gen.element [word, Text.toTitle word, Text.toUpper word])
            parseConfidence spelled === Just confidence

        it "reads no confidence from a part of the word" $
            parseConfidence "Pot" `shouldBe` Nothing

        it "reads a round back" . hedgehog $ do
            r <- forAll genRound
            tripping r roundText parseRound

        it "refuses round 0 and a leading zero" $ do
            roundFrom 0 `shouldBe` Nothing
            map parseRound ["0", "01", "", "-1"]
                `shouldBe` [Nothing, Nothing, Nothing, Nothing]
            map parseFindingNo ["0", "01"] `shouldBe` [Nothing, Nothing]
            map parseLine ["0", "01"] `shouldBe` [Nothing, Nothing]

        it "reads a location back leniently, a range included" . hedgehog $ do
            location <- forAll genLocation
            tripping location locationText readLocation

        it "reads a location of one line or none back strictly" . hedgehog $ do
            location <- forAll (Gen.filter oneLineAtMost genLocation)
            tripping location locationText parseLocation

        it "reads a path with no line as the whole file" $
            fmap locationText (parseLocation "src/a.ts") `shouldBe` Just "src/a.ts"

        it "takes a file's line counting from 1" $
            map (\n -> lineAt (line n) ["a", "b"]) [1, 2] `shouldBe` [Just "a", Just "b"]

        it "takes no line past a file's end" $ do
            lineAt (line 3) ["a", "b"] `shouldBe` Nothing
            lineAt (line 1) [] `shouldBe` Nothing

        it
            "takes no line past a machine word's reach, which an Int would wrap to line 1"
            $ lineAt (line (2 ^ (64 :: Int) + 1)) ["a", "b"] `shouldBe` Nothing

        it "spans the same lines whichever end comes first" . hedgehog $ do
            (a, b) <- forAll ((,) <$> genLine <*> genLine)
            spanning a b === spanning b a

        it "reads each way a reviewer spells a place as the one it means" . hedgehog $ do
            location <- forAll genLocation
            spelled <- forAll (Gen.element (spellings location))
            readLocation spelled === Just location

        it "reads a reviewer's place leniently" $
            map
                (fmap locationText . readLocation)
                [ "a.ts:64-72"
                , "a.ts:72-64"
                , "a.ts:4-4"
                , "a.ts:64–72"
                , "a.ts#L64-L72"
                , "a.ts#L64-72"
                , "a.ts#L7"
                , "`a.ts:7`"
                , "a#b.ts"
                , "a.ts:0"
                , "a.ts:x"
                , "a.ts:"
                ]
                `shouldBe` map
                    Just
                    [ "a.ts:64-72"
                    , "a.ts:64-72"
                    , "a.ts:4"
                    , "a.ts:64-72"
                    , "a.ts:64-72"
                    , "a.ts:64-72"
                    , "a.ts:7"
                    , "a.ts:7"
                    , "a#b.ts"
                    , "a.ts"
                    , "a.ts"
                    , "a.ts"
                    ]

        it "reads the line out of each near-miss a reviewer writes" . hedgehog $ do
            path' <- forAll genPath
            (a, b) <- forAll ((,) <$> genLine <*> genLine)
            column <- forAll genLine
            (near, lines') <- forAll (Gen.element (nearMisses path' a b column))
            readLocation near === Just (AtLines path' lines')

        it "guesses no line from a word that only holds one" $
            map
                (fmap locationText . readLocation)
                [ "v1:2/x"
                , "v1:2/"
                , "a#L"
                , "a#L2/x"
                , "a.ts:12abc"
                , "a.ts:12.5"
                , "a.ts:x line 3"
                , "a.ts outline 12"
                , "a.ts line twelve"
                , "a.ts 12"
                , "a.ts L2 cache"
                , "a.ts: 12 callers"
                , "app/(group)/[id].tsx"
                ]
                `shouldBe` [ Just "v1"
                           , Just "v1"
                           , Just "a#L"
                           , Just "a#L2/x"
                           , Just "a.ts"
                           , Just "a.ts"
                           , Just "a.ts"
                           , Nothing
                           , Nothing
                           , Nothing
                           , Nothing
                           , Just "a.ts"
                           , Just "app/(group)/[id].tsx"
                           ]

        it "keeps the brackets a path's own name holds" $
            map
                (fmap locationText . readLocation)
                [ "[slug].tsx:12"
                , "(auth)/a.ts:L12"
                , "([slug]/a.ts:12)"
                , "app/[id]/a.ts line 12"
                ]
                `shouldBe` map
                    Just
                    ["[slug].tsx:12", "(auth)/a.ts:12", "[slug]/a.ts:12", "app/[id]/a.ts:12"]

        it "reads any text as nothing, or as a place that reads back" . hedgehog $ do
            written <- forAll genPlaceText
            let read' = readLocation written
            cover 10 "lines" (any (isJust . locationLines) read')
            cover 10 "nothing" (isNothing read')
            (readLocation . locationText =<< read') === read'

        it "reads no place from text with no path" $
            map readLocation [":3", "", "``", "#L3", "a b:3"]
                `shouldBe` [Nothing, Nothing, Nothing, Nothing, Nothing]

        it "refuses a path that is empty or holds a space or a colon" $
            map (fmap pathText . parsePath) ["", "a b", "a:b", "a\x2028"]
                `shouldBe` [Nothing, Nothing, Nothing, Nothing]

        it "refuses a path that could end a code span or open HTML in the posted review" $
            map (fmap pathText . parsePath) ["a`<details>", "a`b", "a<b"]
                `shouldBe` [Nothing, Nothing, Nothing]

        it "refuses a location whose line is not a number from 1" $
            map parseLocation ["a.ts:0", "a.ts:x", ":3", "a.ts:"]
                `shouldBe` [Nothing, Nothing, Nothing, Nothing]

        it "reads a finding id back, hyphenated lanes and groups included" . hedgehog $ do
            fid <- forAll genFindingId
            tripping fid findingIdText parseFindingId

        it "spells a finding id as round, reviewer and number" $
            fmap findingIdText (parseFindingId "2.house-rules.3")
                `shouldBe` Just "2.house-rules.3"

        it "refuses a finding id with an unknown reviewer or a part missing" $
            map parseFindingId ["2.nobody.1", "2.blockers", "2.G0.1", "2.blockers.1.4"]
                `shouldBe` [Nothing, Nothing, Nothing, Nothing]

    describe "marker" $ do
        it "reads a finding's, a summary's or a part's marker back" . hedgehog $ do
            marker <- forAll genMarker
            parseMarker (renderMarker marker) === Just marker

        it "is spelled as the posted review carries it" $
            map
                renderMarker
                [ FindingMarker (findingId "2.blockers.1") round2 Unstated
                , FindingMarker (findingId "2.blockers.1") round2 (Stated Stored)
                , SummaryMarker round2
                ]
                `shouldBe` [ "<!-- review:F2.blockers.1 round:2 -->"
                           , "<!-- review:F2.blockers.1 round:2 exposure:stored -->"
                           , "<!-- review:summary round:2 -->"
                           ]

        it "reads a finding's marker with no or an unknown exposure as Unstated" $
            map
                parseMarker
                [ "<!-- review:F2.blockers.1 round:2 -->"
                , "<!-- review:F2.blockers.1 round:2 exposure:public -->"
                , "<!-- review:F2.blockers.1 round:2 exposure: -->"
                ]
                `shouldBe` replicate 3 (Just (FindingMarker (findingId "2.blockers.1") round2 Unstated))

        it "reads a finding's marker whatever follows its exposure token" . hedgehog $ do
            fid <- forAll genFindingId
            posted <- forAll genRound
            junk <- forAll (Gen.text (Range.linear 0 24) Gen.unicode)
            let marked =
                    "<!-- review:F"
                        <> findingIdText fid
                        <> " round:"
                        <> roundText posted
                        <> " exposure:"
                        <> junk
                        <> " -->"
            case parseMarker marked of
                Just (FindingMarker fid' posted' _) -> (fid', posted') === (fid, posted)
                Just other -> do
                    annotate (show other)
                    failure
                -- A line break moves the marker off the last line; a second round is ambiguous.
                Nothing -> assert (any (`Text.isInfixOf` junk) ["\n", " round:"])

        it "reads no summary or part marker with an exposure" $
            map
                parseMarker
                [ "<!-- review:summary round:2 exposure:stored -->"
                , "<!-- review:part sha:"
                    <> shaHex
                    <> " progress:complete part:1/1 round:2 exposure:stored -->"
                ]
                `shouldBe` [Nothing, Nothing]

        it "spells a part's marker with its head, progress, place and comment count" $
            map
                (fmap renderMarker)
                [ (\index -> PartMarker sha round2 (InProgress Triaged) index Uncounted)
                    <$> partIndex 1 2
                , (\index -> PartMarker sha round2 Complete index (Counted 3)) <$> partIndex 2 2
                ]
                `shouldBe` [ Just
                                ("<!-- review:part sha:" <> shaHex <> " progress:triaged part:1/2 round:2 -->")
                           , Just
                                ( "<!-- review:part sha:"
                                    <> shaHex
                                    <> " progress:complete part:2/2 comments:3 round:2 -->"
                                )
                           ]

        it "reads no part marker whose comment count is not a number from 0" $
            map
                ( \count ->
                    parseMarker
                        ( "<!-- review:part sha:"
                            <> shaHex
                            <> " progress:complete part:1/1 comments:"
                            <> count
                            <> " round:1 -->"
                        )
                )
                ["", "-1", "01", "x"]
                `shouldBe` [Nothing, Nothing, Nothing, Nothing]

        it "reads no part marker whose number is past its total or zero" $
            map
                ( \place ->
                    parseMarker
                        ( "<!-- review:part sha:"
                            <> shaHex
                            <> " progress:complete part:"
                            <> place
                            <> " round:1 -->"
                        )
                )
                ["3/2", "0/1"]
                `shouldBe` [Nothing, Nothing]

        it "reads only the body's trailing marker, whatever the reviewer wrote above it"
            . hedgehog
            $ do
                marker <- forAll genMarker
                above <- forAll (Gen.list (Range.linear 0 4) genReviewText)
                let body = Text.unlines (map nonBlankText above <> ["", renderMarker marker, ""])
                parseMarker body === Just marker

        it "reads no marker that is not on the last line" $
            parseMarker "<!-- review:F1.blockers.1 round:1 -->\nThe reviewer's last word."
                `shouldBe` Nothing

        it "reads no marker with text around it on its line" $
            parseMarker "See <!-- review:F1.blockers.1 round:1 -->" `shouldBe` Nothing

        it "reads no marker of an unknown subject" $
            map
                parseMarker
                ["<!-- review:Summary round:1 -->", "<!-- review:summary round:0 -->"]
                `shouldBe` [Nothing, Nothing]

    describe "fingerprint" $ do
        it "is the same across rounds whatever the id, line, severity, why or fix"
            . hedgehog
            $ do
                finding <- forAll (genFinding genFindingId genLocation)
                other <- forAll (genFinding genFindingId genLocation)
                reviewer <- forAll (sameRule finding.id.reviewer)
                title <- forAll (respelled finding.title)
                let again =
                        other
                            { id = other.id {reviewer}
                            , location = atPath (locationPath finding.location) other.location
                            , title
                            }
                fingerprint again === fingerprint finding

        it "differs when the path, the rule or the title differs" . hedgehog $ do
            finding <- forAll (genFinding genFindingId genLocation)
            path' <- forAll (Gen.filter (/= locationPath finding.location) genPath)
            reviewer <- forAll (otherRule finding.id.reviewer)
            let moved = finding {location = atPath path' finding.location}
                ruled = finding {id = finding.id {reviewer}}
                retitled = finding {title = text (nonBlankText finding.title <> " also")}
            assert (all ((/= fingerprint finding) . fingerprint) [moved, ruled, retitled])

        it "is the SHA-256 of path, rule and folded title joined by NUL, frozen as v1" $
            fingerprintText
                ( fingerprint
                    (findingAt "2.G3.1" (atLine (path "src/a.ts") (line 4)) Major)
                        { title = text "  Leaks   the KEY "
                        }
                )
                -- printf 'src/a.ts\0requirements\0leaks the key' | sha256sum
                `shouldBe` "179db7f084faf9fb7285330019382de87911456b893e77d247c6f1dfda8421bd"

    describe "titleKey" $
        it "folds case and collapses spaces, as the fingerprint reads a title" $
            map (titleKey . text) ["  Leaks   the KEY ", "leaks the key", "Leaks the keys"]
                `shouldBe` [ titleKey (text "leaks the key")
                           , titleKey (text "leaks the key")
                           , titleKey (text "leaks the keys")
                           ]

    describe "origin" $ do
        it "is this round for an id raised in it, else the round that raised it" $ do
            let raisedIn r = FindingId {round = r, reviewer = LaneId TestsLane, n = no 1}
            (origin round2 (raisedIn round2), origin round2 (raisedIn round1))
                `shouldBe` (ThisRound, Earlier round1)
  where
    round1 = round' 1
    round2 = round' 2
    shaHex = "0123456789abcdef0123456789abcdef01234567"
    sha = Sha shaHex

genJudgements :: Gen [Judgement]
genJudgements = Gen.list (Range.linear 0 4) Gen.enumBounded

{- | The fewest of @total@ files read that make enough coverage, found by
search: every smaller count falls short.
-}
leastEnoughRead :: Natural -> Maybe Natural
leastEnoughRead total = find (\read' -> enoughCoverage (Coverage read' total)) [0 .. total]

-- | Any share of up to 200 files read, the empty diff included.
genCoverage :: Gen Coverage
genCoverage = do
    total <- Gen.integral (Range.linear 0 200)
    read' <- Gen.integral (Range.constant 0 total)
    pure (Coverage read' total)

-- | Another reviewer of the same rule: the lane itself, or any group.
sameRule :: ReviewerId -> Gen ReviewerId
sameRule = \case
    LaneId lane -> pure (LaneId lane)
    GroupId _ -> GroupId <$> Gen.integral (Range.linear 1 12)

-- | The markdown and punctuation a model writes around a word: @**@, a backtick, an escaped quote, a full stop.
genWrapper :: Gen Text.Text
genWrapper =
    Gen.text (Range.linear 0 4) (Gen.element ("*_`~.,;:!?()[]<>\"'\\ \t" :: String))

-- | A reviewer of another rule.
otherRule :: ReviewerId -> Gen ReviewerId
otherRule reviewer = Gen.filter ((/= ruleText reviewer) . ruleText) genReviewerId

-- | The same title in other case and spacing: each word upper or lower, any run of blanks around it.
respelled :: NonBlank -> Gen NonBlank
respelled title = do
    words' <- traverse cased (Text.words (nonBlankText title))
    gaps <- traverse (const blanks) (() : map (const ()) words')
    pure (text (mconcat (zipWith (<>) gaps (words' <> [""]))))
  where
    cased word = Gen.element [word, Text.toUpper word, Text.toLower word]
    blanks = Gen.text (Range.linear 1 3) (Gen.element [' ', '\t'])

atPath :: Path -> Location -> Location
atPath to = \case
    InFile _ -> InFile to
    AtLines _ lines' -> AtLines to lines'

locationLines :: Location -> Maybe Lines
locationLines = \case
    InFile _ -> Nothing
    AtLines _ lines' -> Just lines'

{- | Each near-miss of a place at these two lines and a column, beside the
lines it means.
-}
nearMisses :: Path -> Line -> Line -> Line -> [(Text.Text, Lines)]
nearMisses path' a b column =
    [ (file <> ":" <> from <> at, oneLine a)
    , (file <> ":" <> from <> "-" <> to <> at, spanning a b)
    , (file <> ":" <> from <> at <> "-" <> to <> at, spanning a b)
    , (file <> ":" <> from <> at <> "-" <> to, oneLine a)
    , (file <> ":L" <> from, oneLine a)
    , (file <> ":L" <> from <> "-L" <> to, spanning a b)
    , (file <> "#L" <> from <> "C1-L" <> to <> "C9", spanning a b)
    , (file <> ":" <> from <> "," <> to, oneLine a)
    , (file <> " line " <> from, oneLine a)
    , (file <> " Lines " <> from <> "-" <> to, spanning a b)
    , (file <> " (line " <> from <> ")", oneLine a)
    , (file <> ", line " <> from <> ": a title", oneLine a)
    , ("`" <> file <> "` line " <> from, oneLine a)
    , ("`" <> file <> "`:" <> from, oneLine a)
    , ("**" <> file <> ":" <> from <> "**", oneLine a)
    , (file <> ":" <> from <> "-", oneLine a)
    , (file <> ":" <> from <> "),", oneLine a)
    , (file <> "#L" <> from <> ":", oneLine a)
    , (file <> ":" <> from <> " and a few words", oneLine a)
    , (file <> ": " <> from, oneLine a)
    , (file <> ": " <> from <> "-" <> to, spanning a b)
    , (file <> " L" <> from, oneLine a)
    , (file <> " (L" <> from <> ")", oneLine a)
    , (file <> ":l" <> from, oneLine a)
    , (file <> " at line " <> from, oneLine a)
    , (file <> " on line " <> from, oneLine a)
    , (file <> ":line " <> from, oneLine a)
    , ("(" <> file <> ":" <> from <> ")", oneLine a)
    , ("(" <> file <> ":" <> from <> " and more)", oneLine a)
    , ("[" <> file <> ":" <> from <> "]", oneLine a)
    , ("(" <> file <> " line " <> from <> ")", oneLine a)
    , ("<" <> file <> ":" <> from <> ">", oneLine a)
    , ("\"" <> file <> ":" <> from <> "\"", oneLine a)
    , ("'" <> file <> "':" <> from, oneLine a)
    , ("\x201C" <> file <> "\x201D line " <> from, oneLine a)
    , (file <> ":" <> from <> ".." <> to, spanning a b)
    ]
        <> rising
  where
    -- A spaced range reads only where it rises, so a title's count is not its end.
    rising
        | a < b =
            [ (file <> ":" <> from <> " - " <> to, spanning a b)
            , (file <> ":" <> from <> " to " <> to, spanning a b)
            , (file <> " (lines " <> from <> " to " <> to <> ")", spanning a b)
            ]
        | otherwise = []
    file = pathText path'
    from = lineText a
    to = lineText b
    at = ":" <> lineText column

{- | Pieces of places and junk, joined. No @#L@: a file's own name may hold
one, and the whole file it reads as then spells lines.
-}
genPlaceText :: Gen Text.Text
genPlaceText = (<>) <$> Gen.element ["", "a.ts", "src/b:12"] <*> pieces
  where
    pieces =
        Text.concat
            <$> Gen.list
                (Range.linear 0 5)
                ( Gen.frequency
                    [ (4, Gen.element ["a.ts", ":12", ":0", "-", ",", "7"])
                    , (4, Gen.element [" ", " line ", " (line ", ")", "`", "**", "L3", "/"])
                    , (1, Gen.text (Range.linear 0 3) (Gen.filter (/= '#') Gen.unicode))
                    ]
                )

-- | A whole file, or one line of it: what the strict reader takes.
oneLineAtMost :: Location -> Bool
oneLineAtMost = \case
    InFile _ -> True
    AtLines _ lines' -> isNothing (rangeEnd lines')

{- | The ways a reviewer writes a place: as the kernel spells it, in
backticks, with an en dash, the ends swapped, or as a GitHub anchor.
-}
spellings :: Location -> [Text.Text]
spellings location = case location of
    InFile path' -> [pathText path', "`" <> pathText path' <> "`"]
    AtLines path' lines' ->
        [ locationText location
        , "`" <> locationText location <> "`"
        , pathText path' <> ":" <> joined "–" start end
        , pathText path' <> ":" <> joined "-" end start
        , pathText path' <> "#L" <> joined "-L" start end
        ]
      where
        start = lineText (linesStart lines')
        end = lineText (linesEnd lines')
        joined dash a b
            | a == b = a
            | otherwise = a <> dash <> b
