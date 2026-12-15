-- | A verdict's rules: the reach a proven bad finding needs, its checking, and its quote's place.
module State.Review.VerificationSpec (spec) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Review.Finding (Decision (..), FindingId, Path, Severity (..))
import State.Review.FindingGen (
    genCategory,
    genDecision,
    genEvidence,
    genFindingId,
    genFixVerdict,
    genGroupStanding,
    genPath,
    genReach,
    genReason,
    genSeverity,
    genVerification,
 )
import State.Review.Fixtures (line, quoted)
import State.Review.Verification (
    Checking (..),
    Evidence (..),
    GroupStanding (..),
    Quote (..),
    Verification (..),
    VerifyRefusal (..),
    checking,
    quoteRefusal,
    renderRefusal,
    verdictRefusal,
 )
import State.Step.Artifact (knownNonBlank)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Review.Verification" $ do
    describe "verdictRefusal" $ do
        it "refuses a Proven Major or Blocker with no reach" . hedgehog $ do
            severity <- forAll (Gen.element [Major, Blocker])
            (kept, at, fix) <- forAll ((,,) <$> genKept <*> genEvidence <*> genFixVerdict)
            verdictRefusal (Just kept) (Proven severity at Nothing fix)
                === Just (NoReach severity)

        it "takes a Proven finding with a reach, or a Minor or Nit one without"
            . hedgehog
            $ do
                kept <- forAll genKept
                verification <-
                    forAll
                        ( Gen.choice
                            [ Proven <$> genSeverity <*> genEvidence <*> (Just <$> genReach) <*> genFixVerdict
                            , Proven
                                <$> Gen.element [Nit, Minor]
                                <*> genEvidence
                                <*> pure Nothing
                                <*> genFixVerdict
                            ]
                        )
                verdictRefusal (Just kept) verification === Nothing

        it "takes an Unproven or Disproven verdict on a kept finding" . hedgehog $ do
            kept <- forAll genKept
            verification <-
                forAll
                    (Gen.choice [Unproven <$> genReason, Disproven <$> genReason <*> genEvidence])
            verdictRefusal (Just kept) verification === Nothing

        it "refuses any verdict on a finding triage dropped or never decided" . hedgehog $ do
            decision <- forAll (Gen.maybe (Gen.filter dropped genDecision))
            verification <- forAll genVerification
            verdictRefusal decision verification === Just NotKept

    describe "checking" $ do
        it "is the finding's verdict whatever its group's standing" . hedgehog $ do
            (findingId, verification) <- forAll ((,) <$> genFindingId <*> genVerification)
            verdicts <- forAll (Map.insert findingId verification <$> genVerdicts)
            groups <- forAll genGroups
            checking verdicts groups findingId === Checked verification

        it "is NotChecked in a Settled or PastCap group with no verdict" . hedgehog $ do
            findingId <- forAll genFindingId
            standing <- forAll (Gen.element [Settled, PastCap])
            verdicts <- forAll (verdictsWithout findingId)
            groups <- forAll (groupsWith findingId standing)
            checking verdicts groups findingId === NotChecked

        it "is Pending in an Open group with no verdict" . hedgehog $ do
            findingId <- forAll genFindingId
            verdicts <- forAll (verdictsWithout findingId)
            groups <- forAll (groupsWith findingId Open)
            checking verdicts groups findingId === Pending

        it "is Pending in no group with no verdict" . hedgehog $ do
            findingId <- forAll genFindingId
            verdicts <- forAll (verdictsWithout findingId)
            groups <- forAll (groupsWithout findingId)
            checking verdicts groups findingId === Pending

    describe "quoteRefusal" $ do
        it "takes a quote cut from the evidence's line, spaces around it trimmed"
            . hedgehog
            $ do
                fileLines <- forAll (Gen.list (Range.linear 1 20) (genLineOf ['a' .. 'z']))
                n <- forAll (Gen.int (Range.linear 1 (length fileLines)))
                slice <-
                    forAll (Gen.filter (Text.any (/= ' ')) (genSliceOf (fileLines !! (n - 1))))
                (before, after) <- forAll ((,) <$> genSpaces <*> genSpaces)
                let cut = before <> slice <> after
                path' <- forAll genPath
                quoteRefusal (evidence path' n cut) fileLines === Nothing

        it "refuses a quote not on the evidence's line" . hedgehog $ do
            fileLines <- forAll (Gen.list (Range.linear 1 20) (genLineOf ['a' .. 'm']))
            n <- forAll (Gen.int (Range.linear 1 (length fileLines)))
            cut <- forAll ((<> "z") <$> genLineOf ['a' .. 'z'])
            path' <- forAll genPath
            let at = evidence path' n cut
            quoteRefusal at fileLines === Just (QuoteNotAt at)

        it "refuses a line past the file's end" . hedgehog $ do
            fileLines <- forAll (Gen.list (Range.linear 0 20) (genLineOf ['a' .. 'z']))
            past <- forAll (Gen.int (Range.linear 1 5))
            path' <- forAll genPath
            let at = evidence path' (length fileLines + past) "a"
            quoteRefusal at fileLines === Just (QuoteNotAt at)

        it "takes a quote on a CRLF file's line" $
            quoteRefusal (evidenceAt 1 "x = 1") ["let x = 1\r"] `shouldBe` Nothing

        it "refuses a quote that stands only on another line" $ do
            let at = evidenceAt 1 "x = 1"
            quoteRefusal at ["let y = 2", "let x = 1"] `shouldBe` Just (QuoteNotAt at)

        it "refuses a quote spanning two lines' text" $ do
            let at = evidenceAt 1 "a b"
            quoteRefusal at ["a", "b"] `shouldBe` Just (QuoteNotAt at)

    describe "renderRefusal" $ do
        it "names the place a quote is not at" $
            renderRefusal (QuoteNotAt (evidenceAt 3 "  x = 1 "))
                `shouldBe` "the quote `x = 1` is not on src/a.hs:3"

        it "names the severity that needs a reach" $
            renderRefusal (NoReach Blocker) `shouldSatisfy` Text.isInfixOf "Blocker"

        it "names the file read for a missing file or base" $
            map renderRefusal [FileAbsent (evidenceAt 3 "x"), NoBase (evidenceAt 3 "x")]
                `shouldSatisfy` all (Text.isInfixOf "src/a.hs:3")

genKept :: Gen Decision
genKept = Kept <$> genSeverity <*> genCategory

dropped :: Decision -> Bool
dropped = \case
    Kept _ _ -> False
    Dropped _ -> True

genVerdicts :: Gen (Map FindingId Verification)
genVerdicts =
    Map.fromList
        <$> Gen.list (Range.linear 0 6) ((,) <$> genFindingId <*> genVerification)

verdictsWithout :: FindingId -> Gen (Map FindingId Verification)
verdictsWithout findingId = Map.delete findingId <$> genVerdicts

genGroups :: Gen [(NonEmpty FindingId, GroupStanding)]
genGroups =
    Gen.list
        (Range.linear 0 4)
        ((,) <$> Gen.nonEmpty (Range.linear 1 4) genFindingId <*> genGroupStanding)

-- | Groups none of which holds the finding.
groupsWithout :: FindingId -> Gen [(NonEmpty FindingId, GroupStanding)]
groupsWithout findingId = filter ((findingId `notElem`) . fst) <$> genGroups

-- | Groups, one of which holds the finding, among others, at the standing given.
groupsWith ::
    FindingId -> GroupStanding -> Gen [(NonEmpty FindingId, GroupStanding)]
groupsWith findingId standing = do
    others <- groupsWithout findingId
    mates <- filter (/= findingId) <$> Gen.list (Range.linear 0 3) genFindingId
    ids <- Gen.shuffle (findingId : mates)
    at <- Gen.int (Range.linear 0 (length others))
    let (before, after) = splitAt at others
    pure (before <> [(NonEmpty.fromList ids, standing)] <> after)

-- | One line's text of these letters and spaces, at least one letter.
genLineOf :: [Char] -> Gen Text
genLineOf letters = do
    letter <- Gen.element letters
    rest <-
        Gen.text
            (Range.linear 0 30)
            (Gen.frequency [(4, Gen.element letters), (1, pure ' ')])
    pure (Text.cons letter rest)

-- | A part of the text, one character or more.
genSliceOf :: Text -> Gen Text
genSliceOf whole = do
    start <- Gen.int (Range.linear 0 (Text.length whole - 1))
    size <- Gen.int (Range.linear 1 (Text.length whole - start))
    pure (Text.take size (Text.drop start whole))

genSpaces :: Gen Text
genSpaces = Gen.text (Range.linear 0 3) (pure ' ')

evidence :: Path -> Int -> Text -> Evidence
evidence path' n cut =
    Evidence
        { path = path'
        , line = line (fromIntegral n)
        , quote = Quote (knownNonBlank cut)
        }

-- | Evidence in @src/a.hs@.
evidenceAt :: Natural -> Text -> Evidence
evidenceAt = quoted "src/a.hs"
