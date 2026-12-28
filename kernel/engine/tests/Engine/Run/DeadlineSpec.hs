module Engine.Run.DeadlineSpec (spec) where

import Data.Time (UTCTime (..), fromGregorian)
import Engine.Run.Deadline (epochDeadline)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Engine.Run.Deadline" $ do
    describe "epochDeadline" $ do
        it "reads whole seconds since the Unix epoch" $
            epochDeadline "1796904000" `shouldBe` Just noon

        it "reads no deadline from text that is not digits alone" $
            map epochDeadline ["", "-5", " 5", "5 ", "1.5", "+5", "12abc", "2026-12-10"]
                `shouldBe` replicate 8 Nothing
  where
    noon = UTCTime (fromGregorian 2026 12 10) 43200
