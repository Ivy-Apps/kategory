-- | The flows-tenx suite: that folder's unit specs alone.
module Main (main) where

import FlowsTenxSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook FlowsTenxSpecs.spec)
