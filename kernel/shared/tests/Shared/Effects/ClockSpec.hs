module Shared.Effects.ClockSpec (spec) where

import Data.Foldable (traverse_)
import Data.Time (
    NominalDiffTime,
    UTCTime (..),
    addUTCTime,
    diffUTCTime,
    fromGregorian,
 )
import Effectful (runEff, runPureEff)
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Effects.Clock (now, sleep, within)
import Shared.Effects.Impl.Clock (runClockIO)
import Shared.Testlib.Doubles.Clock (runClockFake)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "Shared.Effects.Clock" $ do
        it "reads the time at least the slept duration later" $ do
            (before, after) <- runEff . runClockIO $ (,) <$> now <*> (sleep wait *> now)

            -- Each reading is floored to the millisecond, so the gap may lose up to one.
            diffUTCTime after before `shouldSatisfy` (>= wait - 0.001)

        it "gives what an action within the limit gives" $
            runEff (runClockIO (within 60 (pure 'a'))) >>= (`shouldBe` Just 'a')

        it "stops an action past the limit, and gives nothing" $
            runEff (runClockIO (within wait (sleep 60))) >>= (`shouldBe` Nothing)

    describe "Shared.Testlib.Doubles.Clock" $ do
        it "reads the start plus the slept duration" $
            fst (runPureEff . runClockFake start $ sleep 1.5 *> now)
                `shouldBe` addUTCTime 1.5 start

        it "stands still on a non-positive sleep, as threadDelay returns at once" $
            fst (runPureEff . runClockFake start $ sleep (-2) *> now) `shouldBe` start

        it "moves on by the sum of its sleeps and ends where it was last read"
            . hedgehog
            $ do
                waits <- forAll $ Gen.list (Range.linear 0 20) seconds
                let (read', end) = runPureEff . runClockFake start $ traverse_ sleep waits *> now

                read' === addUTCTime (sum waits) start
                end === read'
  where
    wait = 0.02 :: NominalDiffTime
    start = UTCTime (fromGregorian 2026 12 14) 0
    seconds = (/ 1000) . fromInteger <$> Gen.integral (Range.linear 0 100000)
