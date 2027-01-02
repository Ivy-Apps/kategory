{- | Every projection the store keeps, each with its rows function: a new
group of tables is its fact's @View.Table@, or an @App.Store@ module when it
joins several facts, and one entry in 'groups'. A run's rows in all of them
come from one trace of its log.
-}
module App.Projections (projections, rows) where

import App.Store.Context qualified as Context
import App.Store.Runs qualified as Runs
import App.Store.Spans qualified as Spans
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Engine.Graph.Stored.StateName (stateNameText)
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Store.Projection (Projection)
import Engine.Store.Table (Insert)
import Facts.Feedback.Api (FeedbackEvent (..))
import Facts.Feedback.Api qualified as Feedback
import Facts.Gaps.Api (GapEvent (..))
import Facts.Gaps.Api qualified as Gaps
import Facts.Notes.Api (NoteEvent (..))
import Facts.Planning.Api (PlanningEvent (..))
import Facts.Questions.Api (QuestionEvent (..))
import Facts.Questions.Api qualified as Questions
import Facts.Requirements.Api (RequirementEvent (..))
import Facts.Review.Api (ReviewEvent (..))
import Facts.Review.Api qualified as Review
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Facts.Workgraph.Api qualified as Tasks
import Numeric.Natural (Natural)
import Run.Event (Envelope (..), Event (..), Source (..))
import Run.Fold (runStart, trace, traceLenient)
import Run.Role (graphOf)
import Run.State (RunState (..), ScopedFan (..), nodeName, recordedPr)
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
        Questions.TableReading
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
    OfEngine Started {} -> NoLine
    OfEngine Extended {} -> NoLine
    OfGap Gapped {} -> NoLine
    Took {} -> NoLine
    OfEngine Stopped {} -> NoLine
    OfEngine Reopened {} -> NoLine
    OfQuestion (Asked asking _) -> QuestionLine (Questions.AskedAt asking)
    OfQuestion RetaggedSecurity {} -> NoLine
    OfQuestion (RuledOn qid proposal) -> QuestionLine (Questions.RuledAt qid proposal)
    OfQuestion Forwarded {} -> NoLine
    OfQuestion (Answered qid reply by _) -> QuestionLine (Questions.AnsweredAt qid reply by)
    OfQuestion QuestionParked {} -> NoLine
    OfEngine Overridden {} -> NoLine
    OfEngine Refused {} -> NoLine
    OfWorkgraph Spawning {} -> NoLine
    OfWorkgraph (Spawned child) -> TaskLine (Tasks.SpawnedAt child)
    OfWorkgraph Resumed {} -> NoLine
    OfWorkgraph HandedBack {} -> NoLine
    OfWorkgraph TaskMoved {} -> NoLine
    OfWorkgraph (Held ref url) -> TaskLine (Tasks.HeldAt ref url)
    OfWorkgraph ActedOn {} -> NoLine
    OfWorkgraph TaskAdded {} -> NoLine
    OfWorkgraph TaskChanged {} -> NoLine
    OfWorkgraph TaskDropped {} -> NoLine
    OfEngine Restarted -> NoLine
    OfEngine WorkerHandedBack {} -> NoLine
    OfEngine AgentEnded {} -> NoLine
    OfWorkgraph Gone {} -> NoLine
    OfEngine Voided {} -> NoLine
    OfEngine WorktreeMoved {} -> NoLine
    OfNote ArtifactLogged {} -> NoLine
    OfNote Noted {} -> NoLine
    OfNote Retiered {} -> NoLine
    HandedOver {} -> NoLine
    OfEngine SessionStarted {} -> NoLine
    OfGap GapMoved {} -> NoLine
    OfGap GapSourced {} -> NoLine
    OfGap GapSame {} -> NoLine
    OfEngine SpanStarted {} -> NoLine
    OfEngine SpanEnded {} -> NoLine
    OfEngine SpanBound {} -> NoLine
    OfWorkgraph EpicMoved {} -> NoLine
    OfWorkgraph TaskHead {} -> NoLine
    OfWorkgraph TaskBaseChanged {} -> NoLine
    OfNote Instructed {} -> NoLine
    OfEngine Launched {} -> NoLine
    OfQuestion UserNeeded {} -> NoLine
    OfQuestion UserNeededDone {} -> NoLine
    OfNote StopgapSet {} -> NoLine
    OfNote StopgapUnset {} -> NoLine
    OfNote UserMessage {} -> NoLine
    OfNote FactLogged {} -> NoLine
    OfPlanning PlanChanged {} -> NoLine
    OfWorkgraph SliceAdded {} -> NoLine
    OfWorkgraph SliceChanged {} -> NoLine
    OfWorkgraph SliceDropped {} -> NoLine
    OfWorkgraph SliceMoved {} -> NoLine
    OfRequirement RequirementAdded {} -> NoLine
    OfRequirement RequirementChanged {} -> NoLine
    OfRequirement RequirementDropped {} -> NoLine
    OfFeedback (FedBack sentiment words') -> FeedbackLine (feedbackRow sentiment words')
    OfReview ReviewerPlanted {} -> NoLine
    OfReview ReviewerDropped {} -> NoLine
    OfReview ReviewerMoved {} -> NoLine
    OfReview ReviewGathered {} -> NoLine
    OfReview CausesListed {} -> NoLine
    OfReview CauseOwned {} -> NoLine
    OfReview ShardPlanned {} -> NoLine
    OfReview ShardDropped {} -> NoLine
    OfReview FileDeferred {} -> NoLine
    OfReview FileReviewed {} -> NoLine
    OfReview FindingRaised {} -> NoLine
    OfReview FindingTriaged {} -> NoLine
    OfReview FindingVerified {} -> NoLine
    OfReview VerifierPlanted {} -> NoLine
    OfReview VerifiersPastCap {} -> NoLine
    OfReview ConcernDropped {} -> NoLine
    OfReview RequirementJudged {} -> NoLine
    Observed {} -> NoLine
    SelfResumed {} -> NoLine
    HandedOut {} -> NoLine
    OfEngine Titled {} -> NoLine
    Chief {} -> NoLine
    Roadmap {} -> NoLine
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
