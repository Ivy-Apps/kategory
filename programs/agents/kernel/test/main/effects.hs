-- | The effects suite: the effects feature's unit specs alone.
module Main (main) where

import EffectsSpecs qualified
import Test.Hspec (hspec)
import TestHook (unitHook)

main :: IO ()
main = hspec (unitHook EffectsSpecs.spec)
