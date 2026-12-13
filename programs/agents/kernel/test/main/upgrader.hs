-- | The upgrader suite: the upgrader feature's unit specs alone.
module Main (main) where

import Test.Hspec (hspec)
import TestHook (unitHook)
import UpgraderSpecs qualified

main :: IO ()
main = hspec (unitHook UpgraderSpecs.spec)
