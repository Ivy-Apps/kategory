-- | The facts-workgraph suite: that folder's unit specs alone.
module Main (main) where

import FactsWorkgraphSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook FactsWorkgraphSpecs.spec)
