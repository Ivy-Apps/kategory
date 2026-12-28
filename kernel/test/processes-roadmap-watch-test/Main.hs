-- | The processes-roadmap-watch suite: that folder's unit specs alone.
module Main (main) where

import ProcessesRoadmapWatchSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook ProcessesRoadmapWatchSpecs.spec)
