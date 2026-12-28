{- | What the outcome of a build step or a fan-out's step changes in the work
graph, or needs of it. The run's fold calls each where its check or change
stands in the fold's own order.
-}
module Facts.Workgraph.Logic.Evolve (
    -- * A build step's outcome
    built,
    drawsSlices,

    -- * A fan-out step's outcome
    fanOutcome,
    startsRound,
    endsWork,
    basesOf,
) where

import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Engine.Graph.Flow (Name)
import Engine.Graph.Step (Outcome)
import Engine.Plan.Work qualified as Work
import Facts.Workgraph.Data.Derived.TaskWork (TaskWork)
import Facts.Workgraph.Data.Stored.Step.Build (BuildStep, Outcome (..))
import Facts.Workgraph.Data.Stored.Step.Fan (FanStep, Outcome (..))
import Facts.Workgraph.Logic.Task (Refusal, agreed, broken, closed, unnamed)
import Numeric.Natural (Natural)
import Shared.Stored.StepArtifact (
    Base,
    BreakdownTasks (..),
    DraftPr,
    Task (..),
    taskList,
 )

-- | The draft PR a draft names.
built :: Outcome (s :: BuildStep) l -> Maybe DraftPr
built = \case
    DraftDone pr -> Just pr
    SliceDone -> Nothing
    ImplementSliceDone -> Nothing
    ImplementDone _ -> Nothing
    RefactorDone _ -> Nothing

{- | @slice@ is done once the plan holds a live slice. The slices' await
needs no outcome: it is left by itself once every live slice is settled.
-}
drawsSlices :: Outcome (s :: BuildStep) l -> Bool
drawsSlices = \case
    SliceDone -> True
    ImplementSliceDone -> False
    ImplementDone _ -> False
    DraftDone _ -> False
    RefactorDone _ -> False

{- | A breakdown, logged at seq @n@, closes its fan-out's drafted plan; a
legacy one listing its tasks sets them, each under an id no breakdown of
the run names. Its end is checked as it is written. @key@ is where the run
keeps the fan-out of a name.
-}
fanOutcome ::
    (Ord key) =>
    Natural ->
    (Name -> key) ->
    Outcome (s :: FanStep) l ->
    Map key TaskWork ->
    Either Refusal (Map key TaskWork)
fanOutcome n key outcome fans = case outcome of
    BreakdownDone fan made ->
        (\done -> Map.insert (key fan) done fans) <$> case made of
            TasksAdded -> agreed (held fan)
            TasksListed tasks ->
                traverse_ (unnamed (Map.elems fans) . (.id)) (taskList tasks)
                    >> broken n tasks (held fan)
    MergeDone fan _ -> fans <$ closed (held fan)
    MergeNextRound fan -> fans <$ closed (held fan)
  where
    held fan = Map.findWithDefault Work.empty (key fan) fans

-- | The 10x's next round agrees on its plan anew.
startsRound :: Outcome (s :: FanStep) l -> Bool
startsRound = \case
    MergeNextRound _ -> True
    BreakdownDone _ _ -> False
    MergeDone _ _ -> False

{- | The run's work ends: @merge.done@. A next round goes on, its epics
still open for it.
-}
endsWork :: Outcome (s :: FanStep) l -> Bool
endsWork = \case
    MergeDone _ _ -> True
    MergeNextRound _ -> False
    BreakdownDone _ _ -> False

-- | The bases a breakdown's tasks name.
basesOf :: Outcome (s :: FanStep) l -> [Base]
basesOf = \case
    BreakdownDone _ made -> case made of
        TasksAdded -> []
        TasksListed tasks -> map (.base) (taskList tasks)
    MergeDone _ _ -> []
    MergeNextRound _ -> []
