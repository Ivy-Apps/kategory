-- | The cli suite: the cli feature's unit specs alone.
module Main (main) where

import CliSpecs qualified
import Test.Hspec (hspec)
import TestHook (unitHook)

main :: IO ()
main = hspec (unitHook CliSpecs.spec)
