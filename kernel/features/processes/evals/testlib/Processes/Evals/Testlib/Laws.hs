-- | The laws of a hand-written sum.
module Processes.Evals.Testlib.Laws (sumsLawfully) where

import Hedgehog (Gen, forAll, (===))
import Test.Hspec (Spec, it)
import Test.Hspec.Hedgehog (hedgehog)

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
