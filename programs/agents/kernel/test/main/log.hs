-- | The log suite: the log feature's unit specs alone.
module Main (main) where

import LogSpecs qualified
import Test.Hspec (hspec)
import TestHook (unitHook)

main :: IO ()
main = hspec (unitHook LogSpecs.spec)
