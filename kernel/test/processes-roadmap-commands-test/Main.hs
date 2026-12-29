-- | The processes-roadmap-commands suite: that folder's unit specs alone.
module Main (main) where

import ProcessesRoadmapCommandsSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (unitHook ProcessesRoadmapCommandsSpecs.spec)
