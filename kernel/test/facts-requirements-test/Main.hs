-- | The facts-requirements suite: that folder's unit specs alone.
module Main (main) where

import FactsRequirementsSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook FactsRequirementsSpecs.spec)
