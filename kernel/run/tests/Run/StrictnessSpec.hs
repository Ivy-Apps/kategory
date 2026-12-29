-- | Who starts a run's spawns: its lead, or the harness's spawner in a strict run.
module Run.StrictnessSpec (spec) where

import Data.Set qualified as Set
import Engine.Run.Stored.Event (Start (..))
import Engine.Run.Stored.Principal (
    Link (..),
    Op (..),
    Parent (..),
    Principal (..),
 )
import Run.Strictness (Spawning (..), spawning)
import Shared.Stored.FlowName (LedFlow (..), ReviewedFlow (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    PlanCall (..),
    ReviewTarget (..),
    RunFlow (..),
    Shape (..),
 )
import Shared.Testlib.Spelled (absolutePath, runId)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Run.Strictness" $
    describe "spawning" $ do
        it "hands a strict run's spawns to the spawner its harness gives it" $
            spawning (review (ByUser OwnPr) [Hooks, Spawner]) `shouldBe` SpawnerSpawns

        it "leaves a strict run's spawns to its lead when its harness gives no spawner" $
            spawning (review (ByUser OwnPr) [Hooks]) `shouldBe` LeadSpawns

        it
            "leaves a lenient child review's spawns to its lead, though a spawner is there"
            $ spawning (review child [Spawner]) `shouldBe` LeadSpawns

        it
            "leaves a user's engineer run's spawns to its lead, though a spawner is there"
            $ spawning (started (Leads Engineer) (ByUser OwnPr) [Spawner])
                `shouldBe` LeadSpawns
  where
    review = started (Reviews Review (ReviewsFrom (Branch "main")))
    child = ByRole (Parent (runId "r7f2") Direct) OwnPr ChildConfirms

started :: RunFlow -> Principal -> [Op] -> Start
started flow principal ops =
    Start
        { flow
        , notes = "notes"
        , principal
        , interface = Set.fromList ops
        , worktree = absolutePath "/work"
        , repo = Nothing
        , deadline = Nothing
        }
