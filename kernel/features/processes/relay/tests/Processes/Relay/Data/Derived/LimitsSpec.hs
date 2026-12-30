module Processes.Relay.Data.Derived.LimitsSpec (spec) where

import Data.Maybe (isJust)
import Processes.Relay.Data.Derived.Limits (limitsOf)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the limits" $ do
    it "leave the ticket decided well under the shell tool's 120 seconds" $
        [open | open <- [40, 41], isJust (limitsOf open 5 900 900 900)] `shouldBe` [40]

    it "count three answers of the terminal app" $
        [open | open <- [37, 38], isJust (limitsOf open 6 900 900 900)] `shouldBe` [37]

    it "are each above 0" $
        map
            isJust
            [ limitsOf 1 1 1 1 1
            , limitsOf 0 1 1 1 1
            , limitsOf 1 0 1 1 1
            , limitsOf 1 1 0 1 1
            , limitsOf 1 1 1 0 1
            , limitsOf 1 1 1 1 0
            ]
            `shouldBe` [True, False, False, False, False, False]
