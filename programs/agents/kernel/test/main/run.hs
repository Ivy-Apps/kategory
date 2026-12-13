-- | The run suite: the run feature's unit specs alone.
module Main (main) where

import RunSpecs qualified
import Test.Hspec (hspec)
import TestHook (unitHook)

main :: IO ()
main = hspec (unitHook RunSpecs.spec)
