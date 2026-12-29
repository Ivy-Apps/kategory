-- | The facts-gaps suite: that folder's unit specs alone.
module Main (main) where

import FactsGapsSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook FactsGapsSpecs.spec)
