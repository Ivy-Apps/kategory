-- | The shared suite: that folder's unit specs alone.
module Main (main) where

import SharedSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook SharedSpecs.spec)
