module Processes.Hooks.Logic.RoleSpec (spec) where

import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Graph.Graph (Node (..), OpenGraph (..))
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Stored.Event (EngineEvent (SpanEnded, SpanStarted))
import Engine.Run.Stored.Span (
    Checkout (..),
    Harness (..),
    SpanEnding (..),
    unreported,
 )
import Hedgehog (evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Hooks.Data.Derived.Event
import Processes.Hooks.Data.Derived.HookName
import Processes.Hooks.Data.Derived.Job
import Processes.Hooks.Logic.Handback
import Processes.Hooks.Logic.Hook
import Processes.Hooks.Logic.Role
import Processes.Hooks.Logic.Spawn
import Processes.Hooks.Testlib.Fixtures (agentOf, called, spawnCall)
import Run.Event (Event (OfEngine, Took))
import Run.State (RunState (..))
import Run.Table (Steps, agentRoles)
import Run.Testlib.LogLines (fuelSet)
import Run.Testlib.Outcomes (pickOf)
import Run.Testlib.RunGen (
    architectGraph,
    g,
    loadStepsWith,
    reviewGraph,
    runAt,
    spawnedIn,
 )
import Shared.Stored.Fuel (Fuel (Balanced))
import Shared.Stored.Id (SpanId (..))
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the hooks" $
    describe "a family's member" $ do
        it
            "opens, follows, warns on and closes its family's fan, and begins as a step runner, as its head does, for any member listed"
            . hedgehog
            $ do
                members <-
                    forAll
                        ( Map.fromList
                            <$> Gen.list
                                (Range.linear 1 4)
                                ( (,) . ("m-" <>)
                                    <$> Gen.text (Range.linear 1 6) Gen.lower
                                    <*> Gen.element ["researcher", "reviewer"]
                                )
                        )
                steps' <- evalIO (loadStepsWith members)
                for_ (Map.toList members) $ \(name, family) -> do
                    fanOf steps' (AgentRole name) === fanOf steps' (AgentRole family)
                    trackedRole steps' (agentOf name)
                        === (AgentRole name <$ trackedRole steps' (agentOf family))
                    wants steps' BeginHook (AgentStart (called (Just (agentOf name))))
                        === Right (Just (Begins (SpawnedWorker (AgentRole name))))

{- | How a fan takes a role: what its spawn records at each place of the
flows that fork it, the warning off each advice, whether the run follows its
hand-back and reads it, and where a research loop stands once its span
opened at the gather and once it ended.
-}
fanOf :: Steps -> AgentRole -> ([[Event]], [Maybe Text], [Bool], Bool, [Node])
fanOf steps role =
    ( [ spawnedAt steps graph' (At place) role
      | graph' <- graphs
      , place <- placesOf graph'
      ]
    , [ offAdvice steps (At place) advised role
      | advised <- agentRoles steps
      , place <- placesOf g
      ]
    , [followedAt steps g state role | state <- [opened, closed]]
    , tracked steps role
    , map (.at) [opened, closed]
    )
  where
    graphs = [g, reviewGraph, architectGraph]
    placesOf graph' =
        Set.toList $
            Set.map fst (Map.keysSet graph'.edges) <> Map.keysSet graph'.groupStates
    -- Seq 0 starts the run, 1 sets its Fuel, 2 and 3 pick research and spawn: 4 starts the span.
    spawn =
        spanStartOf
            steps
            (Harness "claude-code")
            Nothing
            (StateName "gather")
            NoRepo
            (Spawn spawnCall role "research" Nothing)
    openedAt =
        [fuelSet Balanced]
            <> spawnedIn "gather"
            <> [OfEngine (SpanStarted spawn), Took mempty (pickOf "gather" "enough")]
    opened = runAt openedAt
    closed =
        runAt
            ( openedAt
                <> [OfEngine (SpanEnded (SpanId 4) (NoHandback Nothing) unreported Nothing)]
            )
