module Flows.Engineer.Logic.FlowSpec (spec) where

import Data.Either (isRight)
import Engine.Graph.Graph (graph)
import Engine.Graph.Stored.StateName (StateName (..))
import Flows.Blocks.Testlib.Skips (skipsKept)
import Flows.Engineer.Logic.Flow (engineer)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Flows.Engineer.Logic.Flow" $ do
    it "builds: no state has two edges on one event, no loop id is used twice" $
        graph engineer `shouldSatisfy` isRight

    {- The steps #351's Keep law names that this flow runs: @review@ holds the
    security review and the blockers, @describe@ fixes the final rows. Fact
    research is an answer to an ask, not a state (PR 3). @gaps@ runs at every
    level too, so each run ends with its gaps triaged (#622).
    -}
    it "no_mode_skips_kept_steps" $
        skipsKept (graph engineer) (map StateName ["review", "describe", "gaps"])
            `shouldBe` []
