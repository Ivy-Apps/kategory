-- | The review suite: the review feature's unit specs alone.
module Main (main) where

import ReviewSpecs qualified
import Test.Hspec (hspec)
import TestHook (unitHook)

main :: IO ()
main = hspec (unitHook ReviewSpecs.spec)
