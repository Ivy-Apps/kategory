-- | A worker's parsed hand-back turned into what the run at its step records.
module Processes.Handbacks.Logic.Typing (typeHandback) where

import Control.Applicative ((<|>))
import Data.Either (fromRight)
import Data.List (genericLength)
import Data.Maybe (isJust, listToMaybe, maybeToList)
import Data.Text (Text)
import Engine.Graph.Graph (Node (..), OpenGraph, Place (..))
import Engine.Graph.Stored.AgentRole (AgentRole)
import Engine.Run.Stored.Event qualified as Event (EngineEvent (..))
import Facts.Questions.Api (
    Asker (..),
    Asking (..),
    Kind (Stuck),
    Question (..),
    QuestionEvent (Asked),
 )
import Facts.Workgraph.Api qualified as Fan
import Processes.Handbacks.Data.Derived.Handback (
    Handback (..),
    Need (..),
    Token (..),
    Typed (..),
    recorded,
 )
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..))
import Processes.Handbacks.Logic.Child (childOver, fromChild)
import Processes.Handbacks.Logic.Done (
    Commits (..),
    HandsBack (..),
    doneOf,
    sliceEnded,
 )
import Processes.Handbacks.Logic.Step (
    forkedStep,
    runsStep,
    stepHere,
 )
import Processes.Handbacks.Logic.TokenLine (
    handbackEnding,
    handoverWord,
    tokenAsLine,
 )
import Run.Event (Event (OfEngine, OfQuestion))
import Run.Fold (childFan, returnOf)
import Run.Role (leads)
import Run.State (
    RunState (..),
    ScopedFan (..),
    WorkerNode (OnSlice),
    askedAt,
    fanIn,
 )
import Run.Table (Steps, familyOf)
import Shared.Stored.Id (AgentId, SliceId)
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (Sha)

{- | A worker's hand-back as the run at its step records it. @READY@ is the
step's done outcome, from the step's own runner only; a question is asked;
@BLOCKED@, @FAILED@, a plan found wrong and a question with no kind are the
run's own to triage (@state ask --from@): a worker's failure does not stop
the run. A worker's hand-back also says it returned, when it was logged at
work ('returnOf'), its span ended by this hand-back, in full. The sha is
the worktree's HEAD; the qid is the id of the next line, which a question
the run mints counts on from. A hand-back naming a child of a fan-out is
that child's, wherever the run's step is ('childFan'), so a re-plan never
files it as a worker's. The hand-back of a slice's worker ends that worker
('sliceEnded'), wherever the run's step is: its @READY@ is no step's done, as
the slices' await is left by itself once every live slice is merged or
dropped.
-}
typeHandback ::
    Steps ->
    OpenGraph ->
    RunState ->
    Maybe Sha ->
    QId ->
    AgentRole ->
    Maybe AgentId ->
    -- | The slice an implementer worked, when the caller knows it.
    Maybe SliceId ->
    Text ->
    Handback ->
    Either Refusal Typed
typeHandback steps g state worktreeHead next agent agentId slice message handback =
    case (childFan state =<< handback.run) <|> ledFan state agent of
        Just here
            -- Its end is heard already: hearing it again is a goal that holds, and writes nothing.
            | any (childOver state) handback.run -> Right (recorded [])
            | otherwise -> closed [] <$> fromChild state (fanIn state.fans here) handback
        Nothing -> do
            -- Its refusal is raised last, so the step's is told first.
            let sliceEnd = sliceEnded state (familyOf steps agent) agent slice handback
                endsSlice = any (not . null) sliceEnd
            typed <- fromWorker steps g state worktreeHead next agent endsSlice handback
            ended <- sliceEnd
            Right
                ( closed
                    (ended <> maybeToList (returnOf state agent agentId (OnSlice <$> slice) ending))
                    typed
                )
  where
    closed more typed = typed {events = typed.events <> more}
    ending = handbackEnding handback.token message

-- | The fan-out the run is at, when a flow's lead hands back.
ledFan :: RunState -> AgentRole -> Maybe ScopedFan
ledFan state agent =
    listToMaybe
        [ ScopedFan place.scope fan
        | isJust (leads agent)
        , At place <- [state.at]
        , Just fan <- [Fan.fanNamed place.name]
        ]

fromWorker ::
    Steps ->
    OpenGraph ->
    RunState ->
    Maybe Sha ->
    QId ->
    AgentRole ->
    -- | Whether the hand-back ends a slice's worker: its @READY@ is then no step's done.
    Bool ->
    Handback ->
    Either Refusal Typed
fromWorker steps g state worktreeHead next agent endsSlice handback = case handback.token of
    Nothing -> recorded <$> doneUnsaid
    Just (Ready _)
        | endsSlice -> Right (recorded [])
        | otherwise -> recorded <$> done
    Just token@(NeedsDecision need) ->
        prefixed decidedPrefix <$> case need of
            Asks question -> Right (asked question)
            StuckOn why -> Right . asked $ Question stuckQId Stuck why
            PlanWrong _ -> triage agent token
            Untyped _ -> triage agent token
    -- The parent waits: nothing changes in this run.
    Just (Await _ _) -> Right (recorded [])
    Just (AwaitHandover _) -> Left (NotAwaitable handoverWord handback.run)
    Just token@(Blocked _) -> closing <$> triage agent token
    Just token@(Failed _) -> closing <$> triage agent token
  where
    forked = isJust (forkedStep steps g state agent)
    commits =
        Commits
            { worktreeHead
            , reviewedHead = handback.reviewedHead
            , simplified = handback.simplified
            }
    -- How the step here hands back, once its runner is known to be this agent.
    handedBack = do
        (place, step) <-
            maybe (Left (Why "the run is at no step a subagent runs")) Right $
                stepHere steps g state agent
        runsStep steps agent step
        Right (doneOf commits place.scope step)
    done = snd =<< handedBack
    {- The done of a worker whose token does not say it. A forked worker reports
    in its own shape (a researcher's opens with its index): any hand-back
    closes its child. Any other worker's step must take a report.
    -}
    doneUnsaid
        | forked = done
        | otherwise =
            handedBack >>= \case
                (WithToken, _) -> Left NoToken
                (AsReport, events) -> events
    -- A forked worker is done whatever it says: its child hands back first.
    closing = prefixed (if forked then fromRight [] done else [])
    {- A report step's worker delivered its findings beside its decision: the
    step is done too. One whose done needs a field it lacks (a review's head) is not.
    -}
    decidedPrefix = fromRight [] doneUnsaid
    prefixed prefix typed = typed {events = prefix <> typed.events}
    -- The question's line comes after the done prefix: its qid is that line's id.
    stuckQId = case next of
        QId run n -> QId run (n + genericLength decidedPrefix)
    asked question = recorded [OfQuestion (Asked (Asking question (askedAt state) asker) mempty)]
    asker = maybe (Subagent agent) ChildRun handback.run

-- | A token for the run itself to triage, logged so @state next@ advises the triage until the run asks it.
triage :: AgentRole -> Token -> Either Refusal Typed
triage agent token = do
    line <- tokenAsLine token
    Right (Typed [OfEngine (Event.WorkerHandedBack agent line)] (Just line))
