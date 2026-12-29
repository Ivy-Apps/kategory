-- | The processes-autonomous suite: that folder's unit specs alone.
module Main (main) where

import ProcessesAutonomousSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook ProcessesAutonomousSpecs.spec)
