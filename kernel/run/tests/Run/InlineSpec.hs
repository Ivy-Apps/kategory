{- | A whole flow run inline, as a branch of a larger one: the 10x under a
'Scope' named after it. Its skill names its events bare, as in a run of
its own; the run records them in the scope it sits in.
-}
module Run.InlineSpec (spec) where

import App.Command (Command (OnRun), RunCommand (Record), parseCommand)
import App.Next (
    Action (..),
    Advice (..),
    Assignment (..),
    advise,
    nothingRead,
 )
import App.Record (Option (..))
import App.Shell (recordedEvent)
import Control.Monad (foldM, (<=<))
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Graph.Flow (AgentRole (..), ScopePath, scopePath)
import Engine.Graph.Graph (Node (..), OpenGraph)
import Engine.Graph.Step (StateName (..))
import Engine.Plan.Work (Work (..))
import Engine.Run.Stored.Child (Said (Finished))
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Weight (Weight (..))
import Engine.Testlib.ChildGen (childOf)
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Facts.Workgraph.Data.Stored.Step.Fan (engineers)
import Facts.Workgraph.Logic.Task (Notes (..), lookupTask)
import Flows.Tenx.Logic.Flow (tenX)
import Run.Event (Event (..))
import Run.Fold (replay)
import Run.State (Refusal, RunState (..), ScopedFan (..), currentFan, fanAt)
import Run.Table (Steps)
import Run.Testlib.LogLines (logOf, start)
import Run.Testlib.RunGen (loadSteps, scopedIn)
import Shared.Stored.FlowName (LedFlow (..))
import Shared.Stored.StepArtifact (
    RunFlow (..),
    Task (..),
    TaskId (..),
    Url (..),
 )
import Shared.Testlib.Spelled (oneLine, runId)
import Shared.Testlib.TaskFixtures (plainTask, refTo, taskAddArgs)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "a 10x run inline under a Scope" $ do
    steps <- runIO loadSteps
    let walked = walk steps
        actionAt events = (\state -> (advise steps inline noFacts state).action) <$> walked events

    it "takes its bare breakdown in its scope, at its scoped fan-out" $
        fanAt . (.at) <$> walked toFanOut
            `shouldBe` Right (Just (ScopedFan tenXScope engineers))

    it "finds a child's task at the scoped fan-out, as a child's init does" $
        fmap (.id) . (`lookupTask` t1) . currentFan <$> walked toFanOut
            `shouldBe` Right (Just t1)

    it "spawns the task's engineer at the scoped fan-out" $
        actionAt toFanOut
            `shouldBe` Right (Spawn (AgentRole "engineer") (Just (ForTask t1)))

    it
        "resumes a child lost at a restart, and waits on it once its resume is recorded bare"
        $ map actionAt [lost, lost <> [bare ["resumed", "c1"]]]
            `shouldBe` [ Right
                            (Resume (runId "c1") "lost at a restart: a fresh engineer with its spawn prompt")
                       , Right (AwaitChildren (t1 :| []))
                       ]

    it "holds a wake recorded bare in the scoped fan-out, until it is acted on" $
        map
            (fmap ((.notes.held) . currentFan) . walked)
            [handedBack <> [held], handedBack <> [held, bare ["acted", "t1", wake]]]
            `shouldBe` [Right [(t1, Url wake)], Right []]

    it
        "goes on to its merge once every task is settled, advised by its qualified name"
        $ optionCommands <$> actionAt merged
            `shouldBe` Right
                ["state record 10x/merge.done <pr-url>", "state record 10x/merge.next_round"]

    it "ends the run through a bare merge and gaps, every outcome in its scope" $
        (\state -> (state.at, Map.keys state.fans))
            <$> walked (merged <> [bare ["merge.done", pr], bare ["gaps.done"]])
            `shouldBe` Right (Out, [ScopedFan tenXScope engineers])
  where
    t1 = TaskId "t1"
    toFanOut =
        [ logged (OfEngine (Overridden (StateName "10x/breakdown") "the plan is agreed"))
        , recorded (taskAddArgs (plainTask "t1" []))
        , bare ["breakdown.done"]
        ]
    lost =
        toFanOut
            <> [ logged (OfWorkgraph (Spawned (childOf "c1" "t1")))
               , logged (OfEngine Restarted)
               ]
    handedBack =
        toFanOut
            <> [ logged (OfWorkgraph (Spawned (childOf "c1" "t1")))
               , logged
                    ( OfWorkgraph
                        (HandedBack (runId "c1") (Just (refTo "t1")) (Finished (oneLine "PR #1") Routine))
                    )
               ]
    held = bare ["held", "t1", wake]
    merged = handedBack <> [bare ["task", "t1", "merged", pr]]
    pr = "https://github.com/o/r/pull/1"
    wake = "https://github.com/o/r/pull/1#issuecomment-1"
    noFacts = nothingRead
    optionCommands = \case
        Run options -> map (.command) (toList options)
        _ -> []

-- | The 10x, run inline under a scope named after it.
inline :: OpenGraph
inline = scopedIn "10x" tenX

tenXScope :: ScopePath
tenXScope = scopePath "10x"

-- | One step of the run: the event it appends, decided where the run is.
type Step = Steps -> RunState -> Event

{- | The run after these steps, each one's event appended to the log the
steps before it wrote, by the user, of the 10x flow.
-}
walk :: Steps -> [Step] -> Either Refusal RunState
walk steps = replayed <=< foldM append []
  where
    append events next = (\state -> events <> [next steps state]) <$> replayed events
    replayed events =
        replay
            inline
            (logOf (OfEngine (Started start {Event.flow = Leads TenX}) :| events))

-- | An event the shell or a hook appends as it is: no name to resolve.
logged :: Event -> Step
logged event _ _ = event

-- | @state record <words>@, a bare name recorded where the run is.
bare :: [Text] -> Step
bare words' = recorded ("record" : words')

{- | A @state@ command's event, recorded where the run is, as the shell
records it. The seq passed, 0, is the breakdown a @task add@ starting a
plan names in its event: the fold keys the plan on the log's own seq.
-}
recorded :: [Text] -> Step
recorded argv steps state = case parseCommand steps argv of
    Right (_, Right (OnRun (Record recording)))
        | Right event <-
            recordedEvent
                inline
                state
                state.requirements
                Nothing
                Set.empty
                Nothing
                0
                recording ->
            event
    _ -> error ("not a recording of this test: " <> show argv)
