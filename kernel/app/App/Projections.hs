{- | Every projection the store keeps, each with its rows function: a new
group of tables is one module under "Engine.Store.Projection" and one entry in
'groups'. A run's rows in all of them come from one trace of its log.
-}
module App.Projections (projections, views, rows) where

import App.Store.Context qualified as Context
import App.Store.Runs qualified as Runs
import App.Store.Spans qualified as Spans
import App.Views (views)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Engine.Graph.Step (stateNameText)
import Engine.Store.Projection (Projection)
import Engine.Store.Table (Insert)
import Facts.Feedback.View.Table qualified as Feedback
import Facts.Gaps.View.Table qualified as Gaps
import Facts.Questions.View.Table qualified as Questions
import Facts.Review.View.Table qualified as Review
import Facts.Workgraph.View.Table qualified as Tasks
import Run.Event (Envelope (..), Event (..), Source (..), Start (..))
import Run.Fold (
    RunState (..),
    ScopedFan (..),
    nodeName,
    recordedPr,
    runStart,
    trace,
    traceLenient,
 )
import Run.Role (graphOf)
import Shared.Stored.StepArtifact (
    DraftPr (..),
    branchText,
    nonBlankText,
    runFlowName,
    urlText,
 )

groups :: [(Projection, Reads, NonEmpty (Envelope, RunState) -> [Insert])]
groups =
    [ (Runs.projection, StepsToo, Runs.rows)
    , (Tasks.projection, StepsToo, tasks)
    , (Questions.projection, GraphFree, questions)
    , (Gaps.projection, GraphFree, ofFinal (\s -> Gaps.rows s.run s.gaps))
    , (Context.projection, StepsToo, Context.rows)
    , (Spans.projection, GraphFree, Spans.rows)
    , (Feedback.projection, GraphFree, feedback)
    , (Review.projection, GraphFree, ofFinal (\s -> Review.rows s.run s.review))
    ]

-- | Rows that read the last state of the trace alone.
ofFinal :: (RunState -> [Insert]) -> NonEmpty (Envelope, RunState) -> [Insert]
ofFinal rowsOf = rowsOf . snd . NonEmpty.last

tasks :: NonEmpty (Envelope, RunState) -> [Insert]
tasks trace' =
    Tasks.rows
        Tasks.Reading
            { run = final.run
            , lines = mapMaybe (\(e, _) -> (e.seq,) <$> line e.event) (toList trace')
            , fans =
                [ (scoped.fan, fan)
                | (_, state) <- toList trace'
                , (scoped, fan) <- Map.toList state.fans
                ]
            , epics = final.epics
            }
  where
    final = snd (NonEmpty.last trace')
    line = \case
        Spawned child -> Just (Tasks.SpawnedAt child)
        Held ref url -> Just (Tasks.HeldAt ref url)
        _ -> Nothing

questions :: NonEmpty (Envelope, RunState) -> [Insert]
questions trace' =
    Questions.rows
        Questions.Reading
            { run = final.run
            , lines = mapMaybe (\(e, _) -> (e.seq,) <$> line e.event) (toList trace')
            , hooked =
                Map.fromList
                    [(digest, e.seq) | (e, _) <- toList trace', Hook digest <- [e.source]]
            , pending = concatMap ((.pending) . snd) (toList trace')
            , needs = final.needs
            }
  where
    final = snd (NonEmpty.last trace')
    line = \case
        Asked asking _ -> Just (Questions.AskedAt asking)
        RuledOn qid proposal -> Just (Questions.RuledAt qid proposal)
        Answered qid reply by _ -> Just (Questions.AnsweredAt qid reply by)
        _ -> Nothing

feedback :: NonEmpty (Envelope, RunState) -> [Insert]
feedback trace' =
    Feedback.rows
        [ Feedback.FeedbackRow
            { runId = e.run
            , id = e.seq
            , sentiment
            , text = nonBlankText words'
            , step = stateNameText (nodeName state.at)
            , prUrl = urlText <$> recordedPr state
            , headBranch = branchText . (.branch) <$> state.drafted
            }
        | (e, state) <- toList trace'
        , FedBack sentiment words' <- [e.event]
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
