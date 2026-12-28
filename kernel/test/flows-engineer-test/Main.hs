-- | The flows-engineer suite: that folder's unit specs alone.
module Main (main) where

import FlowsEngineerSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook FlowsEngineerSpecs.spec)
