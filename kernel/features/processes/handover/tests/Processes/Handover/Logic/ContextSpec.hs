module Processes.Handover.Logic.ContextSpec (spec) where

import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
import Processes.Handover.Logic.Context
import Processes.Handover.Testlib.RelayGen (predecessor, successorSession)
import Run.Event (Event (..))
import Run.Testlib.LogLines (inSession, line)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Handover.Logic.Context" $ do
    describe "crossings" $ do
        let limits = Limits (Tokens 100) (Tokens 200)
            -- The context of each call in turn, each crossing logged as the hook logs it.
            calls session = foldl (call session) ([], [])
            call session (said, logged) now =
                let crossed = crossings limits (Tokens now) (Just session) logged
                    steps = map (SelfResumed . crossedStep (Tokens now)) crossed
                    lines' = zipWith line [fromIntegral (length logged) + 1 ..] steps
                 in (said <> [crossed], logged <> map (inSession session) lines')
        it "crosses each limit once, at the first call at or past it" $
            fst (calls predecessor [90, 150, 180, 210, 260])
                `shouldBe` [[], [WarnCrossed], [], [StopCrossed], []]
        it "crosses both limits in one jump" $
            fst (calls predecessor [250]) `shouldBe` [[WarnCrossed, StopCrossed]]
        it "logs each limit the context reached once, whatever calls the hook saw"
            . hedgehog
            $ do
                sizes <-
                    forAll (Gen.list (Range.linear 1 10) (Gen.integral (Range.linear 0 300)))
                let said = concat (fst (calls predecessor sizes))
                    top = maximum sizes
                said === [WarnCrossed | top >= 100] <> [StopCrossed | top >= 200]
        it "lets a successor session cross a limit its predecessor crossed" $ do
            let (_, logged) = calls predecessor [150]
            crossings limits (Tokens 150) (Just successorSession) logged
                `shouldBe` [WarnCrossed]
