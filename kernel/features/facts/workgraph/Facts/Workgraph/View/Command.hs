-- | The arguments the task commands take, read.
module Facts.Workgraph.View.Command (
    depsOf,
    taskNamed,
) where

import Data.Set (Set)
import Data.Text (Text)
import Shared.Stored.StepArtifact (TaskId, parseNamesOrNone, parseTaskId)

-- | @--after@: the tasks a task waits on, or @none@ ('parseNamesOrNone').
depsOf :: Text -> Either Text (Set TaskId)
depsOf =
    parseNamesOrNone
        (taskNamed "a dependency's task id, as --after t1,t2 or --after none")

-- | A task id a flag names, or the given error.
taskNamed :: Text -> Text -> Either Text TaskId
taskNamed missing = maybe (Left missing) Right . parseTaskId
