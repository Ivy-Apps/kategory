{- | Every projection the store keeps, each with its rows function: a new
group of tables is its fact's @View.Table@, or an @App.Store@ module when it
joins several facts, and one entry in 'groups'. A run's rows in all of them
come from one trace of its log.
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
import Engine.Run.Stored.Event (Start (..))
import Engine.Store.Projection (Projection)
import Engine.Store.Table (Insert)
import Facts.Feedback.View.Table qualified as Feedback
import Facts.Gaps.View.Table qualified as Gaps
import Facts.Questions.View.Table qualified as Questions
import Facts.Review.View.Table qualified as Review
import Facts.Workgraph.View.Table qualified as Tasks
import Numeric.Natural (Natural)
import Run.Event (Envelope (..), Event (..), Source (..))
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
ofFinal rowsOf = rowsOf . finalOf

-- | The last state of the trace.
finalOf :: NonEmpty (Envelope, RunState) -> RunState
finalOf = snd . NonEmpty.last

tasks :: NonEmpty (Envelope, RunState) -> [Insert]
tasks trace' =
    Tasks.rows
        Tasks.Reading
            { run = final.run
            , lines = linesOf task trace'
            , fans =
                [ (scoped.fan, fan)
                | (_, state) <- toList trace'
                , (scoped, fan) <- Map.toList state.fans
                ]
            , epics = final.epics
            }
  where
    final = finalOf trace'
    task = \case
        TaskLine line -> Just line
        QuestionLine _ -> Nothing
        FeedbackLine _ -> Nothing
        NoLine -> Nothing

questions :: NonEmpty (Envelope, RunState) -> [Insert]
questions trace' =
    Questions.rows
        Questions.Reading
            { run = final.run
            , lines = linesOf question trace'
            , hooked =
                Map.fromList $
                    mapMaybe (\(e, _) -> (,e.seq) <$> digestOf e.source) (toList trace')
            , pending = foldMap ((.pending) . snd) trace'
            , needs = final.needs
            }
  where
    final = finalOf trace'
    question = \case
        QuestionLine line -> Just line
        TaskLine _ -> Nothing
        FeedbackLine _ -> Nothing
        NoLine -> Nothing
    digestOf = \case
        Hook digest -> Just digest
        Cli -> Nothing

feedback :: NonEmpty (Envelope, RunState) -> [Insert]
feedback =
    Feedback.rows . mapMaybe (\(e, state) -> said e state (lineOf e.event)) . toList
  where
    said e state = \case
        FeedbackLine row -> Just (row e state)
        TaskLine _ -> Nothing
        QuestionLine _ -> Nothing
        NoLine -> Nothing

-- | The lines of a trace one table reads, each with its seq.
linesOf :: (Line -> Maybe a) -> NonEmpty (Envelope, RunState) -> [(Natural, a)]
linesOf wanted = mapMaybe (\(e, _) -> (e.seq,) <$> wanted (lineOf e.event)) . toList

-- | What an event tells the tables here.
data Line
    = TaskLine Tasks.Line
    | QuestionLine Questions.Line
    | -- | The user's words, as the row they make of their line and the state it left.
      FeedbackLine (Envelope -> RunState -> Feedback.FeedbackRow)
    | NoLine

-- | Each event is spelled, so a new one says here whether a table reads it.
lineOf :: Event -> Line
lineOf = \case
    Started {} -> NoLine
    Extended {} -> NoLine
    Gapped {} -> NoLine
    Took {} -> NoLine
    Stopped {} -> NoLine
    Reopened {} -> NoLine
    Asked asking _ -> QuestionLine (Questions.AskedAt asking)
    RetaggedSecurity {} -> NoLine
    RuledOn qid proposal -> QuestionLine (Questions.RuledAt qid proposal)
    Forwarded {} -> NoLine
    Answered qid reply by _ -> QuestionLine (Questions.AnsweredAt qid reply by)
    QuestionParked {} -> NoLine
    Overridden {} -> NoLine
    Refused {} -> NoLine
    Spawning {} -> NoLine
    Spawned child -> TaskLine (Tasks.SpawnedAt child)
    Resumed {} -> NoLine
    HandedBack {} -> NoLine
    TaskMoved {} -> NoLine
    Held ref url -> TaskLine (Tasks.HeldAt ref url)
    ActedOn {} -> NoLine
    TaskAdded {} -> NoLine
    TaskChanged {} -> NoLine
    TaskDropped {} -> NoLine
    Restarted -> NoLine
    WorkerHandedBack {} -> NoLine
    AgentEnded {} -> NoLine
    Gone {} -> NoLine
    Voided {} -> NoLine
    WorktreeMoved {} -> NoLine
    ArtifactLogged {} -> NoLine
    Noted {} -> NoLine
    Retiered {} -> NoLine
    HandedOver {} -> NoLine
    SessionStarted {} -> NoLine
    GapMoved {} -> NoLine
    GapSourced {} -> NoLine
    GapSame {} -> NoLine
    SpanStarted {} -> NoLine
    SpanEnded {} -> NoLine
    SpanBound {} -> NoLine
    EpicMoved {} -> NoLine
    TaskHead {} -> NoLine
    TaskBaseChanged {} -> NoLine
    Instructed {} -> NoLine
    Launched {} -> NoLine
    UserNeeded {} -> NoLine
    UserNeededDone {} -> NoLine
    StopgapSet {} -> NoLine
    StopgapUnset {} -> NoLine
    SliceAdded {} -> NoLine
    SliceChanged {} -> NoLine
    SliceDropped {} -> NoLine
    SliceMoved {} -> NoLine
    RequirementAdded {} -> NoLine
    RequirementChanged {} -> NoLine
    RequirementDropped {} -> NoLine
    FedBack sentiment words' -> FeedbackLine (feedbackRow sentiment words')
    ReviewerPlanted {} -> NoLine
    ReviewerDropped {} -> NoLine
    ReviewerMoved {} -> NoLine
    ReviewGathered {} -> NoLine
    CausesListed {} -> NoLine
    CauseOwned {} -> NoLine
    ShardPlanned {} -> NoLine
    ShardDropped {} -> NoLine
    FileDeferred {} -> NoLine
    FileReviewed {} -> NoLine
    FindingRaised {} -> NoLine
    FindingTriaged {} -> NoLine
    FindingVerified {} -> NoLine
    VerifierPlanted {} -> NoLine
    VerifiersPastCap {} -> NoLine
    ConcernDropped {} -> NoLine
    RequirementJudged {} -> NoLine
    Observed {} -> NoLine
    SelfResumed {} -> NoLine
    Chief {} -> NoLine
  where
    feedbackRow sentiment words' e state =
        Feedback.FeedbackRow
            { runId = e.run
            , id = e.seq
            , sentiment
            , text = nonBlankText words'
            , step = stateNameText (nodeName state.at)
            , prUrl = urlText <$> recordedPr state
            , headBranch = branchText . (.branch) <$> state.drafted
            }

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
