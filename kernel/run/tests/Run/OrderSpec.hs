-- | Which refusal a line gets when two of the fold's checks would refuse it: the first in the fold's order.
module Run.OrderSpec (spec) where

import Control.Monad (void)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Stored.Event (EngineEvent (..))
import Facts.Workgraph.Api (
    DepsEdit (..),
    EpicMove (..),
    Outcome (..),
    WorkgraphEvent (..),
    allMerged,
    engineers,
    epicMoved,
    opened,
 )
import Run.Event
import Run.Fold (replay)
import Run.State (Refusal (..), RunState)
import Run.Testlib.LogLines (fuelSet, logOf, started)
import Run.Testlib.RunGen (g, tenXReplay, toSlice)
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.StepArtifact (
    Base (..),
    Branch (..),
    EpicName,
    Repo (..),
    Task (..),
    Url (..),
 )
import Shared.Testlib.Spelled (epicNamed, listedOf, titled)
import Shared.Testlib.TaskFixtures (plainTask, refTo)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Run.Order" $ do
    describe "a base on an epic the run never opened" $ do
        it "is refused before the id an added task takes from another" $
            void (tenXRun [OfWorkgraph (TaskAdded 1 (onEpic "t1"))])
                `shouldBe` unknownEpic
        it "is refused before a changed task no fan-out holds" $
            void (tenXRun [OfWorkgraph (TaskChanged 1 (onEpic "t9"))])
                `shouldBe` unknownEpic
        it "is refused before a rebased task no fan-out holds" $
            void
                ( tenXRun
                    [ OfWorkgraph
                        (TaskBaseChanged (refTo "t9") (OnEpic payments) (titled "moved") DepsKept)
                    ]
                )
                `shouldBe` unknownEpic
        it "is refused before the id a breakdown's task takes from another" $
            void
                ( tenXRun
                    [ overriddenTo "breakdown"
                    , stepTook (BreakdownDone engineers (listedOf (onEpic "t1" :| [])))
                    ]
                )
                `shouldBe` unknownEpic
        it "is refused before an added task with no fan-out to join" $
            void (engineerRun [OfWorkgraph (TaskAdded 1 (onEpic "t1"))])
                `shouldBe` unknownEpic

    it "refuses the merge's end for an unmerged epic before an unmerged task" $
        void
            ( tenXRun
                [ OfWorkgraph (EpicMoved payments opening)
                , overriddenTo "merge"
                , stepTook (MergeDone engineers (Url "pr"))
                ]
            )
            `shouldBe` first EpicRefused (epicMoved payments opening Map.empty >>= allMerged)

    describe "slice.done with no slice drawn" $ do
        it "is refused for its slices where the run takes it" $
            void (engineerRun (toSlice <> [stepTook SliceDone])) `shouldBe` Left NoSlice
        it "is refused for its place first where the run does not" $
            engineerRun [stepTook SliceDone] `shouldSatisfy` \case
                Left NoEdge {} -> True
                _ -> False

    it "refuses an added task while no fan-out is there to join" $
        void (engineerRun [OfWorkgraph (TaskAdded 1 (plainTask "t1" []))])
            `shouldBe` Left NotAtFan

-- | A 10x run at its fan-out with task t1, then these events.
tenXRun :: [Event] -> Either Refusal RunState
tenXRun = tenXReplay (plainTask "t1" [] :| [])

-- | An engineer run, which has no fan-out of tasks, at its gather, then these events.
engineerRun :: [Event] -> Either Refusal RunState
engineerRun = replay g . logOf . (started :|) . (fuelSet Balanced :)

overriddenTo :: Text -> Event
overriddenTo state = OfEngine (Overridden (StateName state) "a test's move")

payments :: EpicName
payments = epicNamed "payments"

opening :: EpicMove
opening = Opens (Repo "o" "r") (Branch "epic/payments")

onEpic :: Text -> Task
onEpic name = (plainTask name []) {base = OnEpic payments}

unknownEpic :: Either Refusal ()
unknownEpic = first EpicRefused (opened Map.empty (OnEpic payments))
