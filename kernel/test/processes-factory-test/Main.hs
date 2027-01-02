-- | The processes-factory suite: that folder's unit specs alone.
module Main (main) where

import ProcessesFactorySpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook ProcessesFactorySpecs.spec)
