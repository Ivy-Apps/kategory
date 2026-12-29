module Facts.Delivery.Logic.EvolveSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Engine.Graph.Step (SomeOutcome (..), StepSet (pack))
import Facts.Delivery.Api
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.StepArtifact (Check (..), Url (..))
import Shared.Testlib.ArtifactGen (genSha)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Delivery.Logic.Evolve" $ do
    it "takes a red CI's failing checks as problems, each once" . hedgehog $ do
        sha <- forAll genSha
        shipped (AwaitCiRed sha (Check "lint" :| [Check "test", Check "lint"]))
            === (Set.fromList [Failing (Check "lint"), Failing (Check "test")], Nothing)

    it "takes the PR a ready leaves, and keeps it as it is at a skipped one alone" $ do
        let done = ReadyDone url
            left = ReadySkipped url
        (shipped done, keepsPr done) `shouldBe` ((Set.empty, Just url), False)
        (shipped left, keepsPr left) `shouldBe` ((Set.empty, Just url), True)

    it "changes nothing at any other outcome" . hedgehog $ do
        SomeOutcome _ _ o <- forAll genQuiet
        (shipped o, keepsPr o) === ((Set.empty, Nothing), False)

    it "keeps no PR it does not name, and names none beside a problem" . hedgehog $ do
        SomeOutcome _ _ o <- forAll (Gen.choice [genQuiet, genLoud])
        let (problems, pr) = shipped o
        cover 10 "keeps the PR" (keepsPr o)
        cover 10 "finds problems" (not (null problems))
        assert (not (keepsPr o) || isJust pr)
        assert (null problems || null pr)
  where
    url = Url "https://github.com/o/r/pull/1"

-- | An outcome that finds no problem and leaves no PR.
genQuiet :: Gen (SomeOutcome ShipStep)
genQuiet =
    Gen.choice
        [ pack . DescribeDone <$> genSha
        , pack . VisualDone <$> genSha
        , pack . SimplifyPrDone <$> genSha
        , pack . AwaitCiGreen <$> genSha
        , pure (pack AwaitCiDeferred)
        , pack . FixPrDone <$> genSha
        , pure (pack GapsDone)
        ]

-- | A red CI, or an end of @ready@.
genLoud :: Gen (SomeOutcome ShipStep)
genLoud =
    Gen.choice
        [ (\sha -> pack . AwaitCiRed sha)
            <$> genSha
            <*> Gen.nonEmpty (Range.linear 1 4) genCheck
        , pack . ReadyDone <$> genUrl
        , pack . ReadySkipped <$> genUrl
        ]
  where
    genCheck = Check <$> Gen.element ["build", "lint", "test"]
    genUrl =
        Url
            <$> Gen.element ["https://github.com/o/r/pull/1", "https://github.com/o/r/pull/2"]
