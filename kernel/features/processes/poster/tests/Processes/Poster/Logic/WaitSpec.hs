module Processes.Poster.Logic.WaitSpec (spec) where

import Data.Time (
    NominalDiffTime,
    UTCTime (..),
    addUTCTime,
    fromGregorian,
 )
import Hedgehog (Gen, annotateShow, assert, cover, forAll)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Poster.Logic.Wait (
    Deadline (..),
    Failures,
    Reason (..),
    Wait (..),
    deadlineMargin,
    failedAgain,
    maxServerWait,
    maxTries,
    next,
    oneFailure,
 )
import Shared.Backoff (Fraction, fraction)
import Shared.Github.Answer (Hint (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "next" $ do
        it "waits as Retry-After's seconds say" $
            nextAt oneFailure (RetryIn 30) `shouldBe` Wait 30
        it "waits a minute with no hint and no jitter" $
            next farDeadline now (fraction 0) oneFailure NoHint `shouldBe` Wait 60
        it "waits under two minutes on the first backoff" $
            next farDeadline now (fraction maxBound) oneFailure NoHint
                `shouldSatisfy` waitsWithin 60 120
        it "caps the backoff at 15 minutes" $
            next farDeadline now (fraction maxBound) (failures 5) NoHint
                `shouldSatisfy` waitsWithin (maxServerWait - 1) maxServerWait
        it "waits 15 minutes when the server asks" $
            nextAt oneFailure (RetryIn maxServerWait) `shouldBe` Wait maxServerWait
        it "gives up when the server asks for more than 15 minutes" $
            nextAt oneFailure (RetryIn (maxServerWait + 1))
                `shouldBe` GiveUp (ServerWaitTooLong (maxServerWait + 1))
        it "gives up on the sixth failed try" $
            nextAt (failures maxTries) (RetryIn 0) `shouldBe` GiveUp OutOfTries
        it "waits after the fifth failed try" $
            nextAt (failures (maxTries - 1)) (RetryIn 0) `shouldBe` Wait 0
        it "waits until a minute before the deadline" $
            next (Deadline (addUTCTime 120 now)) now someShare oneFailure (RetryIn 60)
                `shouldBe` Wait 60
        it "gives up on a wait past a minute before the deadline" $
            next (Deadline (addUTCTime 120 now)) now someShare oneFailure (RetryIn 61)
                `shouldBe` GiveUp (PastDeadline 61)
        it "gives up on a backoff past the deadline" $
            next (Deadline (addUTCTime 100 now)) now (fraction 0) oneFailure NoHint
                `shouldBe` GiveUp (PastDeadline 60)

        it
            "never waits less than 0 s, more than 15 minutes or past the deadline's margin"
            $ hedgehog
            $ do
                deadline <- forAll (genTime (-3600) 7200)
                at <- forAll (genTime (-3600) 3600)
                share <- forAll genFraction
                tried <- forAll (Gen.integral (Range.linear 1 10))
                given <- forAll genHint
                let result = next (Deadline deadline) at share (failures tried) given
                -- The bounds hold only on a wait: make sure the inputs reach one.
                cover 20 "waits" (isWait result)
                case result of
                    Wait wait -> do
                        annotateShow wait
                        assert (wait >= 0)
                        assert (wait <= maxServerWait)
                        assert (addUTCTime wait at <= addUTCTime (negate deadlineMargin) deadline)
                    GiveUp _ -> pure ()

        it "gives up by the sixth failed try of one write" $ hedgehog $ do
            share <- forAll genFraction
            hints <- forAll (Gen.list (Range.singleton 10) genHint)
            let waits =
                    takeWhile isWait $
                        zipWith (next farDeadline now share) (iterate failedAgain oneFailure) hints
            annotateShow waits
            assert (fromIntegral (length waits) < maxTries)

now :: UTCTime
now = UTCTime (fromGregorian 2026 12 15) (12 * 3600)

farDeadline :: Deadline
farDeadline = Deadline (addUTCTime (24 * 3600) now)

someShare :: Fraction
someShare = fraction 0x8000000000000000

-- | The wait as of 'now', far from the deadline.
nextAt :: Failures -> Hint -> Wait
nextAt = next farDeadline now someShare

-- | That many failed tries, from 1.
failures :: Natural -> Failures
failures count = iterate failedAgain oneFailure !! fromIntegral (count - 1)

waitsWithin :: NominalDiffTime -> NominalDiffTime -> Wait -> Bool
waitsWithin low high = \case
    Wait wait -> wait >= low && wait <= high
    GiveUp _ -> False

isWait :: Wait -> Bool
isWait = \case
    Wait _ -> True
    GiveUp _ -> False

-- | A time this many seconds from 'now'.
genTime :: NominalDiffTime -> NominalDiffTime -> Gen UTCTime
genTime low high =
    (`addUTCTime` now) . fromInteger
        <$> Gen.integral (Range.linear (truncate low) (truncate high))

genFraction :: Gen Fraction
genFraction = fraction <$> Gen.word64 Range.constantBounded

genHint :: Gen Hint
genHint =
    Gen.choice
        [ RetryIn . fromInteger <$> Gen.integral (Range.linear 0 3600)
        , RetryAt <$> genTime (-3600) 3600
        , ResetAt <$> genTime (-3600) 3600
        , pure NoHint
        ]
