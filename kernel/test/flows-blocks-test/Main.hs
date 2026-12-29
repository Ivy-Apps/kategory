-- | The flows-blocks suite: that folder's unit specs alone.
module Main (main) where

import FlowsBlocksSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook FlowsBlocksSpecs.spec)
