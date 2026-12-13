-- | The flows suite: the flows feature's unit specs alone.
module Main (main) where

import FlowsSpecs qualified
import Test.Hspec (hspec)
import TestHook (unitHook)

main :: IO ()
main = hspec (unitHook FlowsSpecs.spec)
