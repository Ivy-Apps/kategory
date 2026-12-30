-- | A task and its child as @state next@ states them, and the command that records a task's state.
module Facts.Workgraph.View.Tasks (
    taskLine,
    orphanedText,
    agentLost,
    recordTask,
) where

import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.Waiting (Waiting (..))
import Engine.Plan.Work (ChildRun (..), Work (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Codec (handoverReasonText, reasonText)
import Engine.Run.Stored.Child (Child (..), Said (..), Stop (..))
import Engine.Run.Stored.Span (AgentGone (..))
import Facts.Workgraph.Data.Derived.TaskWork (Notes (..), TaskWork)
import Facts.Workgraph.Data.Stored.Codec (taskStateArgs, taskStateName)
import Facts.Workgraph.Data.Stored.TaskState (TaskState (..))
import Facts.Workgraph.Logic.Task qualified as Task
import Shared.Stored.Id (runIdText)
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.StepArtifact (Task (..), TaskId, taskIdText, urlText)
import Shared.Stored.Text (OneLine, oneLineText)
import Shared.Stored.Words (tshow)

{- | A task of the 10x's breakdown: its latest child and what it said, its PR,
its tries. A child's question shows while it is open, these its ids.
-}
taskLine :: TaskWork -> [QId] -> Task -> Text
taskLine fan open task =
    "task "
        <> taskIdText task.id
        <> ": "
        <> Text.intercalate
            ", "
            ( childText
                <> foldMap (pure . movedText) (Work.statusOf fan task.id)
                <> atWork
                <> ["tries " <> tshow (Work.tries Task.kind fan task.id)]
                <> held
            )
  where
    latestChild = Work.latestChildOf Task.kind fan task.id
    childText = case latestChild of
        Nothing -> ["not started"]
        Just c ->
            [ "child "
                <> runIdText c.child.run
                <> " "
                <> standingText c (Work.standing Task.kind fan c)
            ]
    -- A child that never handed back says "running" already.
    atWork =
        [ "agent at work"
        | Set.member task.id fan.atWork
        , all (isJust . Work.latest) latestChild
        ]
    held =
        [ "held " <> urlText url | (heldTask, url) <- fan.notes.held, heldTask == task.id
        ]
    standingText c = \case
        Work.Running -> runningText c.agent
        Work.Orphaned -> orphanedText c
        Work.HandedBack said -> saidText said
    -- A settled task's child counts as running, even once its agent is released.
    runningText = \case
        Work.Gone (Released why) -> releasedText why
        Work.Gone (HandoverBy _) -> "running"
        Work.LostAtRestart -> "running"
        Work.InSession -> "running"
    saidText = \case
        Finished summary _ -> "finished: " <> oneLineText summary
        AsksUp qid
            | qid `elem` open -> "asks " <> qidText qid
            | Set.member task.id fan.atWork -> "running"
            | otherwise -> "waits to resume"
        Awaits Ci ref -> "awaits CI on " <> oneLineText ref
        Awaits Merge refs -> "awaits the merge of " <> oneLineText refs
        Ended stop -> "stopped " <> reasonText stop.reason <> ": " <> stop.why
    movedText moved =
        "PR " <> taskStateName moved <> case moved of
            InCi url -> " " <> urlText url
            InReview url -> " " <> urlText url
            Merged url -> " " <> urlText url
            Kept url -> " " <> urlText url
            Round url -> " " <> urlText url
            Parked why pr -> foldMap ((" " <>) . urlText) pr <> ": " <> why
            Delivered url -> " " <> urlText url

{- | Why an orphaned child takes a fresh agent: its lead reopened it, a
restart lost its own, or its own is gone.
-}
orphanedText :: Work.ChildRun -> Text
orphanedText c = case (Work.reopened c, agentLost c.agent) of
    (True, _) -> "reopened"
    (False, Just why) -> why
    {- An agent of this session at a node no worker holds: its task was set
    aside, then moved on. Its agent may live, so a fresh one is the safe resume. -}
    (False, Nothing) -> "lost at a restart"

-- | Why a child's agent no longer lives, as its fresh agent's line says; none while it does.
agentLost :: Work.ChildAgent -> Maybe Text
agentLost = \case
    Work.InSession -> Nothing
    Work.LostAtRestart -> Just "lost at a restart"
    Work.Gone (HandoverBy reason) -> Just ("handed over (" <> handoverReasonText reason <> ")")
    Work.Gone (Released why) -> Just (releasedText why)

releasedText :: OneLine -> Text
releasedText why = "released: " <> oneLineText why

-- | The command that records this state of the task.
recordTask :: TaskId -> TaskState -> Text
recordTask task recorded =
    "state record task " <> taskIdText task <> " " <> taskStateArgs recorded
