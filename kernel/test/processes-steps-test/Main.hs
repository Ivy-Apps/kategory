-- | The processes-steps suite: that folder's unit specs alone.
module Main (main) where

import ProcessesStepsSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook ProcessesStepsSpecs.spec)
