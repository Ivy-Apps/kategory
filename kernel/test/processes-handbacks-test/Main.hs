-- | The processes-handbacks suite: that folder's unit specs alone.
module Main (main) where

import ProcessesHandbacksSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook ProcessesHandbacksSpecs.spec)
