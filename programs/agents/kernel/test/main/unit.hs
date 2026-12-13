{- | The unit suite: every feature's specs, in one binary. CI's
@haskell-tests@ runs it, and the quick runners' GHCi session evaluates its
'spec', so it exports that too.
-}
module Main (main, spec) where

import CategorySpecs qualified
import CliSpecs qualified
import EffectsSpecs qualified
import FlowsSpecs qualified
import LogSpecs qualified
import ProtocolSpecs qualified
import ReviewSpecs qualified
import RunSpecs qualified
import Test.Hspec (Spec, hspec)
import TestHook (unitHook)
import UpgraderSpecs qualified

main :: IO ()
main = hspec spec

spec :: Spec
spec =
    unitHook $ do
        CategorySpecs.spec
        FlowsSpecs.spec
        ReviewSpecs.spec
        RunSpecs.spec
        ProtocolSpecs.spec
        EffectsSpecs.spec
        LogSpecs.spec
        CliSpecs.spec
        UpgraderSpecs.spec
