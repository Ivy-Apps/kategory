-- | The processes-relay suite: that folder's unit specs alone.
module Main (main) where

import ProcessesRelaySpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook ProcessesRelaySpecs.spec)
