-- | The processes-evals suite: that folder's unit specs alone.
module Main (main) where

import ProcessesEvalsSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook ProcessesEvalsSpecs.spec)
