-- | The processes-handover suite: that folder's unit specs alone.
module Main (main) where

import ProcessesHandoverSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook ProcessesHandoverSpecs.spec)
