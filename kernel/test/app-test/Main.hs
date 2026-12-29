-- | The app suite: that folder's unit specs alone.
module Main (main) where

import AppSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook AppSpecs.spec)
