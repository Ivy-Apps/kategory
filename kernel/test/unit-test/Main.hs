{- | The unit suite: every folder's specs, in one binary. CI's
@haskell-tests@ runs it, and the quick runners' GHCi session evaluates its
'spec', so it exports that too.
-}
module Main (main, spec) where

import AppSpecs qualified
import EngineSpecs qualified
import FactsGapsSpecs qualified
import FactsNotesSpecs qualified
import FactsQuestionsSpecs qualified
import FactsRequirementsSpecs qualified
import FactsReviewSpecs qualified
import FactsUsageSpecs qualified
import FactsWorkgraphSpecs qualified
import FlowsBlocksSpecs qualified
import FlowsEngineerSpecs qualified
import FlowsTenxSpecs qualified
import FlowsUpgraderSpecs qualified
import ProcessesChiefSpecs qualified
import ProcessesHandbacksSpecs qualified
import ProcessesHandoverSpecs qualified
import ProcessesHooksSpecs qualified
import ProcessesPosterSpecs qualified
import RunSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import SharedSpecs qualified
import Test.Hspec (Spec, hspec)

main :: IO ()
main = hspec spec

spec :: Spec
spec =
    unitHook $ do
        AppSpecs.spec
        EngineSpecs.spec
        FactsGapsSpecs.spec
        FactsNotesSpecs.spec
        FactsQuestionsSpecs.spec
        FactsRequirementsSpecs.spec
        FactsReviewSpecs.spec
        FactsUsageSpecs.spec
        FactsWorkgraphSpecs.spec
        FlowsBlocksSpecs.spec
        FlowsEngineerSpecs.spec
        FlowsTenxSpecs.spec
        FlowsUpgraderSpecs.spec
        ProcessesChiefSpecs.spec
        ProcessesHandbacksSpecs.spec
        ProcessesHandoverSpecs.spec
        ProcessesHooksSpecs.spec
        ProcessesPosterSpecs.spec
        RunSpecs.spec
        SharedSpecs.spec
