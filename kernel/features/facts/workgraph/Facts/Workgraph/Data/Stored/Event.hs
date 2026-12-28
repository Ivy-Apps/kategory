-- | What a run logs of its work: tasks, child runs, epics and slices.
module Facts.Workgraph.Data.Stored.Event (
    WorkgraphEvent (..),
    workgraphEventType,
) where

import Data.Text (Text)
import Engine.Run.Stored.Child (Child, Said)
import Engine.Run.Stored.Span (AgentGone)
import Facts.Workgraph.Data.Stored.EpicMove (EpicMove (..))
import Facts.Workgraph.Data.Stored.Slice (Slice, SliceMove (..))
import Facts.Workgraph.Data.Stored.TaskState (DepsEdit, TaskState)
import Numeric.Natural (Natural)
import Shared.Stored.Id (RunId, SliceId, TaskRef)
import Shared.Stored.StepArtifact (Base, EpicName, NonBlank, Sha, Task, Url)

data WorkgraphEvent
    = -- | The 10x spawns an engineer for the task, before the child's @init@ logs 'Spawned'.
      Spawning TaskRef
    | -- | A child run started for a task, at the fan-out (written by the child's @init@).
      Spawned Child
    | {- | The 10x resumes the child run, which works again until it hands back.
      Its task, if it took one, is copied from the child's 'Spawned'.
      -}
      Resumed RunId (Maybe TaskRef)
    | -- | What a child run's hand-back said, by its run id, and its task as 'Resumed' names it.
      HandedBack RunId (Maybe TaskRef) Said
    | -- | Where a task's PR stands, as the 10x saw it.
      TaskMoved TaskRef TaskState
    | -- | A finding held back from a task's PR, at this url.
      Held TaskRef Url
    | -- | The 10x acted on the task's held wake at this url: it is held no more.
      ActedOn TaskRef Url
    | {- | A task joins the fan-out's plan (@state task add@): at the breakdown
      step, before @breakdown.done@ closes the plan, or after it, as a base
      fix. It joins the breakdown logged at this seq; at
      its own seq, it starts one.
      -}
      TaskAdded Natural Task
    | {- | The task of the breakdown logged at this seq is this one from here
      on, by its id: its other fields replaced whole (@state task change@).
      -}
      TaskChanged Natural Task
    | {- | The task leaves its breakdown: a tombstone, its id never used again
      (@state task drop@).
      -}
      TaskDropped TaskRef
    | {- | The agent of this tasked child run is gone, the run itself live
      (@prov:wasEndedBy@, W3C PROV-DM 5.1.7): no agent is at work on its
      task until the lead resumes it with a fresh one. No try is spent.
      -}
      Gone RunId AgentGone
    | -- | An epic of the run opened, made ready or merged ("Facts.Workgraph.Logic.Epic").
      EpicMoved EpicName EpicMove
    | -- | The commit a task's branch is at, as the 10x saw it: its status stays.
      TaskHead TaskRef Sha
    | {- | The task builds on another base from here on, and why: its
      dependency merged, or the stack was reordered. Its dependencies change
      too, when the edit names them.
      -}
      TaskBaseChanged TaskRef Base NonBlank DepsEdit
    | -- | A slice joins the engineer's plan, last (@state slice add@).
      SliceAdded Slice
    | {- | The slice of its id is this one from here on (@state slice
      change@): changed once a worker was sent, its brief's next version.
      -}
      SliceChanged Slice
    | -- | The slice leaves the plan: a tombstone, its id never used again.
      SliceDropped SliceId
    | -- | A worker sent to the slice or stopped, or the slice merged.
      SliceMoved SliceId SliceMove
    deriving stock (Eq, Show)

-- | An event's type, as the log names it.
workgraphEventType :: WorkgraphEvent -> Text
workgraphEventType = \case
    Spawning _ -> "spawning"
    Spawned _ -> "spawned"
    Resumed _ _ -> "resumed"
    Gone _ _ -> "gone"
    HandedBack {} -> "handed_back"
    TaskMoved _ _ -> "task"
    Held _ _ -> "held"
    ActedOn _ _ -> "acted"
    TaskAdded _ _ -> "task_added"
    TaskChanged _ _ -> "task_changed"
    TaskDropped _ -> "task_dropped"
    EpicMoved _ move -> case move of
        Opens _ _ -> "epic_opened"
        Readies _ -> "epic_ready"
        Merges -> "epic_merged"
    TaskHead _ _ -> "task_head"
    TaskBaseChanged {} -> "task_base_changed"
    SliceAdded _ -> "slice_added"
    SliceChanged _ -> "slice_changed"
    SliceDropped _ -> "slice_dropped"
    SliceMoved _ move -> case move of
        WorkerSent _ -> "slice_spawned"
        WorkerStopped -> "slice_stopped"
        WorkerEnded {} -> "slice_handed_back"
        SliceMerged _ _ -> "slice_merged"
        WorktreeCut _ -> "slice_worktree"
