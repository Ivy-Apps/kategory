module Processes.Evals.Data.Derived.RunSpec (spec) where

import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Evals.Data.Derived.Run (Tally (..))
import Processes.Evals.Testlib.RunGen (genTokens)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "Tally" (sumsLawfully genTally)
    describe "Tokens" (sumsLawfully genTokens)

sumsLawfully :: (Eq a, Monoid a, Show a) => Gen a -> Spec
sumsLawfully gen = do
    it "sums the same however they are grouped" . hedgehog $ do
        a <- forAll gen
        b <- forAll gen
        c <- forAll gen

        (a <> b) <> c === a <> (b <> c)

    it "is unchanged by an empty one on either side" . hedgehog $ do
        some <- forAll gen

        empty <> some === some
        some <> empty === some
  where
    -- Under a name, as hlint takes the law itself for a slip.
    empty = mempty

genTally :: Gen Tally
genTally = Tally <$> count <*> count
  where
    count = Gen.integral (Range.linear 0 100)
