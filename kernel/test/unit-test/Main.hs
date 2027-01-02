{- | The unit suite: every folder's specs, in one binary. CI's
@haskell-tests@ runs it, and the quick runners' GHCi session evaluates its
'spec', so it exports that too.

The upgrader's specs come last, as they did when it was a library of its own.
"Flows.Upgrader.Logic.ScrubSpec" holds a scan to ten seconds, and it takes 2.8
there against 4.1 in the order of the names.
-}
module Main (main, spec) where

import AppSpecs qualified
import EngineSpecs qualified
import FactsDeliverySpecs qualified
import FactsGapsSpecs qualified
import FactsNotesSpecs qualified
import FactsPlanningSpecs qualified
import FactsQuestionsSpecs qualified
import FactsRequirementsSpecs qualified
import FactsReviewSpecs qualified
import FactsRoadmapSpecs qualified
import FactsUsageSpecs qualified
import FactsWorkgraphSpecs qualified
import FlowsBlocksSpecs qualified
import FlowsEngineerSpecs qualified
import FlowsTenxSpecs qualified
import FlowsUpgraderSpecs qualified
import ProcessesAutonomousSpecs qualified
import ProcessesChiefSpecs qualified
import ProcessesEvalsSpecs qualified
import ProcessesFactorySpecs qualified
import ProcessesHandbacksSpecs qualified
import ProcessesHandoverSpecs qualified
import ProcessesHooksSpecs qualified
import ProcessesPosterSpecs qualified
import ProcessesRelaySpecs qualified
import ProcessesRoadmapCommandsSpecs qualified
import ProcessesRoadmapStartSpecs qualified
import ProcessesRoadmapWatchSpecs qualified
import ProcessesStepsSpecs qualified
import RunSpecs qualified
import Shared.Testlib.TestHook (unitHook)
import SharedSpecs qualified
import Test.Hspec (Spec, hspec)

main :: IO ()
main = hspec spec

spec :: Spec
spec =
    unitHook $ do
        ProcessesStepsSpecs.spec
        FactsDeliverySpecs.spec
        FactsPlanningSpecs.spec
        AppSpecs.spec
        EngineSpecs.spec
        FactsGapsSpecs.spec
        FactsNotesSpecs.spec
        FactsQuestionsSpecs.spec
        FactsRequirementsSpecs.spec
        FactsReviewSpecs.spec
        FactsRoadmapSpecs.spec
        FactsUsageSpecs.spec
        FactsWorkgraphSpecs.spec
        FlowsBlocksSpecs.spec
        FlowsEngineerSpecs.spec
        FlowsTenxSpecs.spec
        ProcessesAutonomousSpecs.spec
        ProcessesChiefSpecs.spec
        ProcessesEvalsSpecs.spec
        ProcessesFactorySpecs.spec
        ProcessesHandbacksSpecs.spec
        ProcessesHandoverSpecs.spec
        ProcessesHooksSpecs.spec
        ProcessesPosterSpecs.spec
        ProcessesRelaySpecs.spec
        ProcessesRoadmapCommandsSpecs.spec
        ProcessesRoadmapStartSpecs.spec
        ProcessesRoadmapWatchSpecs.spec
        RunSpecs.spec
        SharedSpecs.spec
        FlowsUpgraderSpecs.spec
