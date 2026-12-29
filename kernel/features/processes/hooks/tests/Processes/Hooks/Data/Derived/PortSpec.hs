module Processes.Hooks.Data.Derived.PortSpec (spec) where

import Data.Foldable (for_)
import Processes.Hooks.Data.Derived.Port
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
    describe "parsePort" $ do
        it "reads a port from 1 to 65535" $
            map portNumber <$> traverse parsePort ["1", "4318", "65535"]
                `shouldBe` Just [1, 4318, 65535]
        it "refuses 0, past 65535 and a non-number" $
            for_ ["0", "65536", "-1", "x", ""] $
                \raw -> parsePort raw `shouldBe` Nothing
        it "names the range it reads" $
            portRangeText `shouldBe` "1 to 65535"
