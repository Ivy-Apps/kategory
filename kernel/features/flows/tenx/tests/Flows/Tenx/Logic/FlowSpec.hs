module Flows.Tenx.Logic.FlowSpec (spec) where

import Data.Either (isRight)
import Data.Map.Strict qualified as Map
import Engine.Graph.Graph (Cap (..), OpenGraph (..), graph)
import Engine.Graph.Meter (AtCap (..), Limit (..), someMeterName)
import Engine.Graph.Stored.StateName (StateName (..))
import Flows.Blocks.Testlib.Skips (skipsKept)
import Flows.Tenx.Logic.Flow (tenX)
import Shared.Stored.Fuel (PerFuel (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Flows.Tenx.Logic.Flow" $ do
    it "builds: no state has two edges on one event, no loop id is used twice" $
        graph tenX `shouldSatisfy` isRight

    -- Max's cap only guards a runaway loop; a spend past it stops the run.
    it "caps the merge's next rounds at 9, 15 or 50 by Fuel, then stops" $
        lookup "Rounds"
            . map (\cap -> (someMeterName cap.meter, (cap.limit, cap.atCap)))
            . Map.elems
            . (.caps)
            <$> graph tenX
            `shouldBe` Right (Just (UpTo <$> PerFuel 9 15 50, Stop))

    {- The steps #351's Keep law names run inside each engineer, whose own spec
    holds them: here no level may skip the await of the engineers, nor
    the merge their PRs end in, nor the run's closing @gaps@ (#622).
    -}
    it "no_mode_skips_kept_steps" $
        skipsKept (graph tenX) (map StateName ["engineers", "merge", "gaps"])
            `shouldBe` []
