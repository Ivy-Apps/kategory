-- | Fan-outs a spec starts from, and the child that works on a task of one.
module Facts.Workgraph.Testlib.TaskWorks (
    fresh,
    oneTask,
    t1,
    childFor,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Child (Child (..))
import Engine.Run.Stored.Principal (ChildTask (..))
import Facts.Workgraph.Data.Derived.TaskWork (TaskWork)
import Facts.Workgraph.Logic.Task (broken)
import Shared.Stored.Id (TaskRef (..))
import Shared.Stored.StepArtifact (TaskId (..), Tasks)
import Shared.Testlib.Spelled (fromRight', runId, tasksOf)
import Shared.Testlib.TaskFixtures (plainTask)

-- | A breakdown's fan-out, logged at seq 1: a first breakdown has no agent at work to refuse it.
fresh :: Tasks -> TaskWork
fresh tasks = fromRight' $ broken 1 tasks Work.empty

-- | A fan-out of @t1@ alone.
oneTask :: TaskWork
oneTask = fresh (tasksOf (plainTask "t1" [] :| []))

t1 :: TaskId
t1 = TaskId "t1"

childFor :: Text -> TaskId -> Child
childFor child taskId = Child (runId child) (Tasked (TaskRef taskId 1)) "worktree"
