-- | The flows-upgrader suite: that folder's unit specs alone.
module Main (main) where

import FlowsUpgraderSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook FlowsUpgraderSpecs.spec)
