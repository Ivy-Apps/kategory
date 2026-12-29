-- | The stderr line of a hit.
module Flows.Upgrader.View.ScrubSpec (spec) where

import Flows.Upgrader.Logic.Scrub (Class (..), Column (..), Hit (..), Line (..))
import Flows.Upgrader.View.Scrub (renderHit)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
    describe "the contract" $
        it "prints a hit as its class, a tab and line:column" $
            renderHit (Hit UserHost (Line 3) (Column 12))
                `shouldBe` "user-host\t3:12"
