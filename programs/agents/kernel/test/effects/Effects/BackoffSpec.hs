module Effects.BackoffSpec (spec) where

import Control.Monad (when)
import Data.ByteString qualified as ByteString
import Data.Time (NominalDiffTime)
import Data.Word (Word64)
import Effects.Backoff (Backoff (..), delay, fraction, fractionOf)
import Hedgehog (Gen, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Effects.Backoff" $ do
    describe "fractionOf" $
        it "reads its bytes big-endian: 0x80 then zeros is a half" $
            fractionOf (ByteString.pack (0x80 : replicate 7 0)) `shouldBe` half

    describe "delay" $ do
        it "waits a share of the base on the first retry" $
            delay store 0 half `shouldBe` 0.025

        it "doubles the ceiling with each retry" $
            delay store 3 half `shouldBe` 0.2

        it "holds the ceiling at the cap" $
            delay store 10 half `shouldBe` 2.5

        it "waits nothing at the zero fraction" $
            delay store 10 (fraction 0) `shouldBe` 0

        it "stays below its ceiling at the largest fraction" $
            delay (Backoff 1 5) 0 (fraction maxBound) `shouldSatisfy` (< 1)

        it "lies between zero and the lesser of the cap and the doubled base" . hedgehog $ do
            b <- forAll backoff
            n <- forAll attempt
            w <- forAll word
            let d = delay b n (fraction w)

            assert (0 <= d && d <= b.cap && d <= b.base * 2 ^ n)

        it "grows with the fraction" . hedgehog $ do
            b <- forAll backoff
            n <- forAll attempt
            w <- forAll word
            w' <- forAll word

            assert (delay b n (fraction (min w w')) <= delay b n (fraction (max w w')))

        it "never shrinks from one retry to the next" . hedgehog $ do
            b <- forAll backoff
            n <- forAll attempt
            w <- forAll word

            assert (delay b n (fraction w) <= delay b (n + 1) (fraction w))

        it "is the fraction of the cap once the doubled base reaches it" . hedgehog $ do
            b <- forAll backoff
            n <- forAll attempt
            w <- forAll word

            -- A backoff whose base is its cap waits that share of the cap from the first retry.
            when (b.base * 2 ^ n >= b.cap) $
                delay b n (fraction w) === delay (Backoff b.cap b.cap) 0 (fraction w)
  where
    store = Backoff {base = 0.05, cap = 5}
    half = fraction (2 ^ (63 :: Int))

backoff :: Gen Backoff
backoff = Backoff <$> milliseconds <*> milliseconds
  where
    milliseconds :: Gen NominalDiffTime
    milliseconds = (/ 1000) . fromInteger <$> Gen.integral (Range.linear 1 100000)

attempt :: Gen Natural
attempt = Gen.integral (Range.linear 0 40)

word :: Gen Word64
word = Gen.word64 Range.constantBounded
