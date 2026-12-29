-- | The processes-roadmap-start suite: that folder's unit specs alone.
module Main (main) where

import ProcessesRoadmapStartSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook ProcessesRoadmapStartSpecs.spec)
