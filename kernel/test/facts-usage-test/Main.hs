-- | The facts-usage suite: that folder's unit specs alone.
module Main (main) where

import FactsUsageSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook FactsUsageSpecs.spec)
