-- | The facts-delivery suite: that folder's unit specs alone.
module Main (main) where

import FactsDeliverySpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook FactsDeliverySpecs.spec)
