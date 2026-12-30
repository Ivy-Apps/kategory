module Processes.Relay.Logic.LimitsSpec (spec) where

import Numeric.Natural (Natural)
import Processes.Relay.Data.Derived.Backend (Limits (..))
import Processes.Relay.Logic.Limits (decisionSeconds, inTime)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the time until the ticket is decided" $ do
    it "counts the three programs, the three answers and the wait for the tab" $
        decisionSeconds (limits 20 5) `shouldBe` 80

    it "is well under the shell tool's 120 seconds, or the limits are refused" $
        map (inTime . (`limits` 5)) [40, 41] `shouldBe` [True, False]
  where
    limits :: Natural -> Natural -> Limits
    limits open answer = Limits {open, answer, idle = 900, end = 900, poll = 900}
