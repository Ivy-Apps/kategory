-- | A child run's hand-back: what its parent records of it, and whether the child is over or gone.
module Processes.Handbacks.Logic.Child (
    typeDirectHandback,
    fromChild,
    childOver,
    childGone,
) where

import Data.Maybe (fromMaybe)
import Engine.Plan.Work qualified as Work
import Engine.Run.Codec (parseStopLine, tokenWordText)
import Engine.Run.Stored.Child (Child (..), Said (..))
import Engine.Run.Stored.Span (TokenWord (..))
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Questions.Api (
    Asker (..),
    Asking (..),
    Question (..),
    QuestionEvent (Asked),
 )
import Facts.Workgraph.Api (
    TaskState (..),
    TaskWork,
    WorkgraphEvent (HandedBack, TaskMoved),
    childRef,
    lookupTask,
    saidPr,
 )
import Facts.Workgraph.Api qualified as Task
import Processes.Handbacks.Data.Derived.Handback (
    Handback (..),
    Need (..),
    Token (..),
    Typed (..),
    recorded,
 )
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..))
import Processes.Handbacks.Logic.TokenLine (
    handoverWord,
    tokenAsLine,
    tokenLine,
 )
import Run.Event (Event (OfQuestion, OfWorkgraph))
import Run.Fold (childFan)
import Run.State (RunState (..), askedAt, fanIn)
import Shared.Stored.Id (RunId, TaskRef (..))
import Shared.Stored.StepArtifact (Shape (..), Task (..))
import Shared.Stored.Text (OneLine)

{- | A direct child's hand-back, wherever this run is: only a question is
this run's, which joins its pending to rule on or forward up. The rest
records nothing: no fan-out tracks the child, and the agent that spawned it
reads its reply.
-}
typeDirectHandback :: RunState -> RunId -> Handback -> Either Refusal Typed
typeDirectHandback state child handback = case handback.token of
    Nothing -> Left NoToken
    Just (NeedsDecision need) -> case need of
        Asks question -> Right (recorded [childAsked state child question])
        StuckOn _ -> Left unaskedByChild
        Untyped _ -> Left unaskedByChild
        PlanWrong _ -> Right (recorded [])
    Just (Ready _) -> Right (recorded [])
    Just (Await _ _) -> Right (recorded [])
    Just (AwaitHandover _) -> Left (NotAwaitable handoverWord handback.run)
    Just (Blocked _) -> Right (recorded [])
    Just (Failed _) -> Right (recorded [])

-- | A question a child run asked in its own run, put to this one.
childAsked :: RunState -> RunId -> Question -> Event
childAsked state child question = OfQuestion (Asked (Asking question (askedAt state) (ChildRun child)) mempty)

unaskedByChild :: Refusal
unaskedByChild =
    Why
        ( "a child asks by state ask in its own run: hand back "
            <> tokenWordText NeedsDecisionWord
            <> " <Kind> <qid>: <question>"
        )

{- | A child run's hand-back at the fan-out: what it said, under its run id,
which it must name. A question it asked joins this run's pending; its stop
leaves the task to another child or a park, and is this run's to triage.
-}
fromChild :: RunState -> TaskWork -> Handback -> Either Refusal Typed
fromChild state fan handback = case handback.run of
    Nothing -> Left (Why "a child's hand-back names its run: add Run: <run id> as line 2")
    Just child -> case handback.token of
        Nothing -> Left NoToken
        Just (Ready summary) ->
            Right . recorded $
                said (Finished summary (weightOf handback)) : foldMap (prMoved fan summary) ref
        Just token@(NeedsDecision need) -> case need of
            Asks question ->
                Right (recorded [said (AsksUp question.qid), childAsked state child question])
            PlanWrong _ -> ended token
            StuckOn _ -> Left unaskedByChild
            Untyped _ -> Left unaskedByChild
        Just (Await waiting awaited) -> Right (recorded [said (Awaits waiting awaited)])
        -- Its parent records nothing once the child's agent is gone ('childGone'), which its caller decides.
        Just (AwaitHandover _) -> Left (NotAwaitable handoverWord (Just child))
        Just token@(Blocked _) -> ended token
        Just token@(Failed _) -> ended token
      where
        ref = childRef fan child
        said = OfWorkgraph . HandedBack child ref
        -- Read back as the log reads it, so an out-of-rounds stop stays one.
        ended token = case parseStopLine (tokenLine token) of
            Just stop -> Typed [said (Ended stop)] . Just <$> tokenAsLine token
            Nothing -> Left . Why $ "line 1 is no stop: " <> tokenLine token

{- | The move of a child's task once it is done: a round's @READY@ keeps its
PR, any other naming its PR first puts the task in review. Neither moves a
task merged by that PR already, as a merged task moves no more.
-}
prMoved :: TaskWork -> OneLine -> TaskRef -> [Event]
prMoved fan summary ref = case (.shape) <$> lookupTask fan ref.task of
    Just (RoundOn pr) -> movedUnlessMerged (fromMaybe pr named) (Kept pr)
    Just OwnPr -> foldMap (\pr -> movedUnlessMerged pr (InReview pr)) named
    Nothing -> []
  where
    named = saidPr summary
    movedUnlessMerged pr moved
        | Task.holds ref.task (Merged pr) fan = []
        | otherwise = [OfWorkgraph (TaskMoved ref moved)]

-- | A hand-back's weightiest ruling: 'Important' when it carries any such line.
weightOf :: Handback -> Weight
weightOf handback = case handback.important of
    [] -> Routine
    _ : _ -> Important

-- | A child of a fan-out that finished or stopped: its end is heard, it hands back nothing more.
childOver :: RunState -> RunId -> Bool
childOver state child =
    any
        (notElem child . map (.child.run) . Work.running . fanIn state.fans)
        (childFan state child)

{- | A tasked child whose agent is gone already, its run live: its own
handover, or the lead, recorded it, so a fresh agent resumes it.
-}
childGone :: RunState -> RunId -> Bool
childGone state child =
    any
        (any (agentGone . (.agent)) . (`Work.lookupChild` child) . fanIn state.fans)
        (childFan state child)
  where
    agentGone = \case
        Work.Gone _ -> True
        Work.InSession -> False
        Work.LostAtRestart -> False
