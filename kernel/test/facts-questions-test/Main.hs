-- | The facts-questions suite: that folder's unit specs alone.
module Main (main) where

import FactsQuestionsSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook FactsQuestionsSpecs.spec)
