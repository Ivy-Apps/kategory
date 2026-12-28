-- | Fan-outs a spec starts from, and the child that works on a task of one.
module Facts.Workgraph.Testlib.TaskWorks (
    fresh,
    oneTask,
    t1,
    childFor,
    ruledInReview,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Engine.Plan.Work (Stamp (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Child (Child (..), Said (..))
import Engine.Run.Stored.Principal (ChildTask (..))
import Engine.Run.Stored.Weight (Weight)
import Facts.Workgraph.Data.Derived.TaskWork (TaskWork)
import Facts.Workgraph.Data.Stored.TaskState (TaskState (..))
import Facts.Workgraph.Logic.Task (Refusal, broken, handedBack, moved, spawned)
import Shared.Stored.Id (TaskRef (..))
import Shared.Stored.StepArtifact (TaskId (..), Tasks, Url (..))
import Shared.Testlib.Spelled (oneLine, runId, tasksOf)
import Shared.Testlib.TaskFixtures (plainTask)

-- | A breakdown's fan-out, logged at seq 1: a first breakdown has no agent at work to refuse it.
fresh :: Tasks -> TaskWork
fresh tasks = either (error . show) id (broken 1 tasks Work.empty)

-- | A fan-out of @t1@ alone.
oneTask :: TaskWork
oneTask = fresh (tasksOf (plainTask "t1" [] :| []))

t1 :: TaskId
t1 = TaskId "t1"

childFor :: Text -> TaskId -> Child
childFor child taskId = Child (runId child) (Tasked (TaskRef taskId 1)) "worktree"

-- | The fan-out of @t1@ in review, its child's READY carrying a ruling of this weight.
ruledInReview :: Weight -> Either Refusal TaskWork
ruledInReview weight =
    spawned (Stamp 2) [] (childFor "c1" t1) oneTask
        >>= handedBack (runId "c1") (Finished (oneLine "https://pr/1") weight)
        >>= moved (Stamp 3) t1 (InReview (Url "https://pr/1"))
