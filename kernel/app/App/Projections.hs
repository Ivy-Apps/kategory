{- | Every projection the store keeps, each with its rows function: a new
group of tables is one module under "Engine.Store.Projection" and one entry in
'groups'. A run's rows in all of them come from one trace of its log.
-}
module App.Projections (projections, views, rows) where

import App.Store.Context qualified as Context
import App.Store.Runs qualified as Runs
import App.Store.Spans qualified as Spans
import App.Views (views)
import Data.List.NonEmpty (NonEmpty (..))
import Engine.Store.Projection (Projection)
import Engine.Store.Table (Insert)
import Facts.Feedback.View.Table qualified as Feedback
import Facts.Gaps.View.Table qualified as Gaps
import Facts.Questions.View.Table qualified as Questions
import Facts.Review.View.Table qualified as Review
import Facts.Workgraph.View.Table qualified as Tasks
import Run.Event (Envelope (..), Start (..))
import Run.Fold (RunState, runStart, trace, traceLenient)
import Run.Role (graphOf)
import Shared.Stored.StepArtifact (runFlowName)

groups :: [(Projection, Reads, NonEmpty (Envelope, RunState) -> [Insert])]
groups =
    [ (Runs.projection, StepsToo, Runs.rows)
    , (Tasks.projection, StepsToo, Tasks.rows)
    , (Questions.projection, GraphFree, Questions.rows)
    , (Gaps.projection, GraphFree, Gaps.rows)
    , (Context.projection, StepsToo, Context.rows)
    , (Spans.projection, GraphFree, Spans.rows)
    , (Feedback.projection, GraphFree, Feedback.rows)
    , (Review.projection, GraphFree, Review.rows)
    ]

{- | What a group's rows read of a trace: lines that need no edge of the
flow's graph alone, which a log the graph has changed under since still
tells ('traceLenient'), or where the run is and what its steps decided too.
-}
data Reads = GraphFree | StepsToo

projections :: [Projection]
projections = [projection | (projection, _, _) <- groups]

{- | A run's rows in every projection, from its log as the fold reads it,
under the flow its first line starts. A log the fold refuses has rows in
the 'GraphFree' groups alone, from its lenient trace: none if that refuses too.
-}
rows :: NonEmpty Envelope -> [Insert]
rows logged@(first :| _) = foldMap (under . graphOf . runFlowName . (.flow)) (runStart first.event)
  where
    under g = case trace g logged of
        Right lines' -> concat [rowsOf lines' | (_, _, rowsOf) <- groups]
        Left _ -> either (const []) graphFreeRows (traceLenient g logged)
    graphFreeRows lines' = concat [rowsOf lines' | (_, needs, rowsOf) <- groups, graphFree needs]
    graphFree = \case
        GraphFree -> True
        StepsToo -> False
