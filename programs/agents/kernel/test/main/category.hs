-- | The category suite: the category feature's unit specs alone.
module Main (main) where

import CategorySpecs qualified
import Test.Hspec (hspec)
import TestHook (unitHook)

main :: IO ()
main = hspec (unitHook CategorySpecs.spec)
