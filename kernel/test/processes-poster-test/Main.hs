-- | The processes-poster suite: that folder's unit specs alone.
module Main (main) where

import ProcessesPosterSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook ProcessesPosterSpecs.spec)
