module State.Review.ClampSpec (spec) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Hedgehog (Gen, assert, eval, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Review.Clamp (
    CapSource (..),
    Capped (..),
    bindingCap,
    capped,
    clamp,
 )
import State.Review.Finding (
    Category (..),
    Confidence (..),
    Exposure (..),
    Severity (..),
    Stated (..),
 )
import State.Review.FindingGen (
    genCategory,
    genSeverity,
    genStated,
    requirementId,
 )
import State.Review.Fixtures (path)
import State.Review.TestCode (Code (..))
import State.Review.Verification (blocking)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Review.Clamp" $ do
    describe "capped" $ do
        it "caps a proven Blocker by each row of the cap table" $
            [ (stated, category, codes, capped Blocker stated category codes)
            | (stated, category, codes, _) <- table
            ]
                `shouldBe` table
        it "binds no cap at or above the reported severity" $
            [ capped reported (Stated Internal) (Bug Confirmed) (Production :| [])
            | reported <- [Major, Minor]
            ]
                `shouldBe` [Uncapped, Uncapped]
        it "credits test code before exposure and category at one severity" $
            capped Blocker Unstated (Requirement (requirementId 1)) (Test :| [])
                `shouldBe` CappedBy ByTestCode Minor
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
        it "decides on any input" . hedgehog $ do
            (reported, stated, category, codes) <- forAll genInput
            _ <- eval (clamp reported stated category codes)
            pure ()
    describe "bindingCap" $ do
        it "gives one severity whatever the rows' order" . hedgehog $ do
            reported <- forAll genSeverity
            rows <- forAll genRows
            shuffled <- forAll (Gen.shuffle rows)
            severityOf reported (bindingCap reported shuffled)
                === severityOf reported (bindingCap reported rows)
        it "takes the first row of two at one severity" $
            bindingCap Blocker [(Minor, ByCategory), (Minor, ByExposure)]
                `shouldBe` CappedBy ByCategory Minor
        it "caps nothing with no rows" . hedgehog $ do
            reported <- forAll genSeverity
            bindingCap reported [] === Uncapped
    describe "blocking" $
        it "blocks exactly at Major and above" . hedgehog $ do
            severity <- forAll genSeverity
            isRight (blocking severity) === (severity >= Major)
  where
    severityOf reported = \case
        Uncapped -> reported
        CappedBy _ severity -> severity

-- | The cap table, a row per case, for a proven Blocker.
table :: [(Stated, Category, NonEmpty Code, Capped)]
table =
    [ (Stated Exposed, Security Confirmed Nothing, shipped, Uncapped)
    , (Stated Stored, DataIntegrity Potential, shipped, Uncapped)
    , (Stated Published, Bug Confirmed, shipped, CappedBy ByExposure Major)
    , (Stated Internal, Bug Potential, shipped, CappedBy ByExposure Major)
    ,
        ( Stated Internal
        , Security Confirmed Nothing
        , shipped
        , CappedBy ByExposure Minor
        )
    , (Stated Unshipped, Bug Confirmed, shipped, CappedBy ByExposure Minor)
    , (Unstated, Bug Confirmed, shipped, CappedBy ByExposure Minor)
    ,
        ( Stated Stored
        , Security Confirmed Nothing
        , Test :| [Test]
        , CappedBy ByTestCode Minor
        )
    , (Stated Stored, Security Confirmed Nothing, Test :| [Production], Uncapped)
    ,
        ( Stated Exposed
        , Requirement (requirementId 1)
        , shipped
        , CappedBy ByCategory Minor
        )
    , (Stated Exposed, Rule (path "CLAUDE.md"), shipped, CappedBy ByCategory Minor)
    , (Stated Exposed, Design, shipped, Uncapped)
    ]
  where
    shipped = Production :| []

genInput :: Gen (Severity, Stated, Category, NonEmpty Code)
genInput = (,,,) <$> genSeverity <*> genStated <*> genCategory <*> genCodes

genCodes :: Gen (NonEmpty Code)
genCodes = Gen.nonEmpty (Range.linear 1 4) (Gen.element [Test, Production])

genRows :: Gen [(Severity, CapSource)]
genRows = Gen.list (Range.linear 0 5) ((,) <$> genSeverity <*> Gen.enumBounded)
