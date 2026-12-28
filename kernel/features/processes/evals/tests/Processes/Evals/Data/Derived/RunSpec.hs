module Processes.Evals.Data.Derived.RunSpec (spec) where

import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Evals.Data.Derived.Run (Tally (..))
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Tally" $ do
    it "sums the same however the tallies are grouped" . hedgehog $ do
        a <- forAll genTally
        b <- forAll genTally
        c <- forAll genTally

        (a <> b) <> c === a <> (b <> c)

    it "is unchanged by an empty tally on either side" . hedgehog $ do
        tally <- forAll genTally

        empty <> tally === tally
        tally <> empty === tally
  where
    -- Under a name, as hlint takes the law itself for a slip.
    empty = mempty :: Tally

genTally :: Gen Tally
genTally = Tally <$> count <*> count
  where
    count = Gen.integral (Range.linear 0 100)
