-- | The facts-planning suite: that folder's unit specs alone.
module Main (main) where

import FactsPlanningSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook FactsPlanningSpecs.spec)
