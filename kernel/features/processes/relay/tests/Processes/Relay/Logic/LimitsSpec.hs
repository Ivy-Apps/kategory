module Processes.Relay.Logic.LimitsSpec (spec) where

import Numeric.Natural (Natural)
import Processes.Relay.Data.Derived.Backend (Limits (..))
import Processes.Relay.Logic.Limits (inTime)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the time until the ticket is decided" $ do
    it "is well under the shell tool's 120 seconds, or the limits are refused" $
        map (inTime . (`limits` 5)) [40, 41] `shouldBe` [True, False]

    it "counts three answers of the terminal app" $
        map (inTime . (`limits` 6)) [37, 38] `shouldBe` [True, False]
  where
    limits :: Natural -> Natural -> Limits
    limits open answer = Limits {open, answer, idle = 900, end = 900, poll = 900}
