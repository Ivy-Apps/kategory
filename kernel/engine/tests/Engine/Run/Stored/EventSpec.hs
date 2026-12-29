module Engine.Run.Stored.EventSpec (spec) where

import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Engine.Run.Stored.Event (childDeadline)
import Hedgehog (Gen, assert, forAll)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Engine.Run.Stored.Event" $ do
    describe "childDeadline" $ do
        it
            "gives a child three quarters of the time from the run's start to its deadline"
            $ childDeadline noon (hoursAfter 4) `shouldBe` hoursAfter 3

        it "lies between the run's start and its deadline" . hedgehog $ do
            deadline <- forAll (genAfter noon)

            let child = childDeadline noon deadline
            assert (noon <= child && child <= deadline)

        it "is never earlier for a later deadline" . hedgehog $ do
            deadline <- forAll (genAfter (hoursAfter (-2)))
            later <- forAll (genAfter deadline)

            assert (childDeadline noon deadline <= childDeadline noon later)
  where
    noon = UTCTime (fromGregorian 2026 12 10) 43200
    hoursAfter hours = addUTCTime (hours * 3600) noon

-- | A time up to a day after this one, at whole milliseconds as a log keeps it.
genAfter :: UTCTime -> Gen UTCTime
genAfter at =
    (\ms -> addUTCTime (fromInteger ms / 1000) at)
        <$> Gen.integral (Range.linear 0 (86400 * 1000))
