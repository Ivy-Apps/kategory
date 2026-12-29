module Facts.Review.Logic.ClampSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Facts.Review.Data.Derived.Verification (
    CapSource (..),
    Capped (..),
    bindingCap,
 )
import Facts.Review.Data.Stored.Finding (
    Category (..),
    Confidence (..),
    Exposure (..),
    Severity (..),
    Stated (..),
 )
import Facts.Review.Logic.Clamp (
    capped,
    cappedSeverity,
    clamp,
 )
import Facts.Review.Logic.TestCode (Code (..))
import Facts.Review.Testlib.FindingGen (genCategory, genSeverity, genStated)
import Facts.Review.Testlib.Fixtures (path)
import Hedgehog (Gen, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Testlib.Spelled (requirementId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Review.Logic.Clamp" $ do
    describe "capped" $ do
        it "caps a proven Blocker by each row of the cap table" $
            [ (stated, category, codes, bound (capped Blocker stated category codes))
            | (stated, category, codes, _) <- table
            ]
                `shouldBe` table
        it "binds no cap at or above the reported severity" $
            [ bound (capped reported (Stated Internal) (Bug Confirmed) (Production :| []))
            | reported <- [Major, Minor]
            ]
                `shouldBe` [Nothing, Nothing]
        it "credits test code before exposure and category at one severity" $
            bound (capped Blocker Unstated (Requirement (requirementId 1)) (Test :| []))
                `shouldBe` Just (ByTestCode, Minor)
        it "names a cap exactly when the clamp lowers the severity" . hedgehog $ do
            (reported, stated, category, codes) <- forAll genInput
            let clamped = clamp reported stated category codes
            case capped reported stated category codes of
                Uncapped -> clamped === reported
                CappedBy _ severity -> do
                    clamped === severity
                    assert (severity < reported)
    describe "clamp" $ do
        it "never raises the severity" . hedgehog $ do
            (reported, stated, category, codes) <- forAll genInput
            assert (clamp reported stated category codes <= reported)
        it "is idempotent" . hedgehog $ do
            (reported, stated, category, codes) <- forAll genInput
            let once = clamp reported stated category codes
            clamp once stated category codes === once
        it "is monotone in the reported severity" . hedgehog $ do
            (reported, stated, category, codes) <- forAll genInput
            other <- forAll genSeverity
            let (low, high) = (min reported other, max reported other)
            assert (clamp low stated category codes <= clamp high stated category codes)
        it "caps an unstated exposure at Minor" . hedgehog $ do
            (reported, _, category, codes) <- forAll genInput
            assert (clamp reported Unstated category codes <= Minor)
        it "caps a finding whose every location is test code at Minor" . hedgehog $ do
            (reported, stated, category, codes) <- forAll genInput
            assert (clamp reported stated category (Test <$ codes) <= Minor)
    describe "bindingCap" $ do
        it "gives one severity whatever the rows' order" . hedgehog $ do
            reported <- forAll genSeverity
            rows <- forAll genRows
            shuffled <- forAll (Gen.shuffle rows)
            cappedSeverity reported (bindingCap reported shuffled)
                === cappedSeverity reported (bindingCap reported rows)
        it "takes the first row of two at one severity" $
            bound (bindingCap Blocker [(Minor, ByCategory), (Minor, ByExposure)])
                `shouldBe` Just (ByCategory, Minor)
        it "caps nothing with no rows" . hedgehog $ do
            reported <- forAll genSeverity
            bound (bindingCap reported []) === Nothing

-- | The cap table, a row per case, for a proven Blocker.
table :: [(Stated, Category, NonEmpty Code, Maybe (CapSource, Severity))]
table =
    [ (Stated Exposed, Security Confirmed Nothing, shipped, Nothing)
    , (Stated Stored, DataIntegrity Potential, shipped, Nothing)
    , (Stated Published, Bug Confirmed, shipped, Just (ByExposure, Major))
    , (Stated Internal, Bug Potential, shipped, Just (ByExposure, Major))
    ,
        ( Stated Internal
        , Security Confirmed Nothing
        , shipped
        , Just (ByExposure, Minor)
        )
    , (Stated Unshipped, Bug Confirmed, shipped, Just (ByExposure, Minor))
    , (Unstated, Bug Confirmed, shipped, Just (ByExposure, Minor))
    ,
        ( Stated Stored
        , Security Confirmed Nothing
        , Test :| [Test]
        , Just (ByTestCode, Minor)
        )
    , (Stated Stored, Security Confirmed Nothing, Test :| [Production], Nothing)
    ,
        ( Stated Exposed
        , Requirement (requirementId 1)
        , shipped
        , Just (ByCategory, Minor)
        )
    , (Stated Exposed, Rule (path "CLAUDE.md"), shipped, Just (ByCategory, Minor))
    , (Stated Exposed, Design, shipped, Nothing)
    ]
  where
    shipped = Production :| []

-- | The cap a 'Capped' names, and the severity it left: 'CappedBy' builds none.
bound :: Capped -> Maybe (CapSource, Severity)
bound = \case
    Uncapped -> Nothing
    CappedBy source severity -> Just (source, severity)

genInput :: Gen (Severity, Stated, Category, NonEmpty Code)
genInput = (,,,) <$> genSeverity <*> genStated <*> genCategory <*> genCodes

genCodes :: Gen (NonEmpty Code)
genCodes = Gen.nonEmpty (Range.linear 1 4) (Gen.element [Test, Production])

genRows :: Gen [(Severity, CapSource)]
genRows = Gen.list (Range.linear 0 5) ((,) <$> genSeverity <*> Gen.enumBounded)
