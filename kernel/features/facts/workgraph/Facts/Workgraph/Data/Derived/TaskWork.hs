{-# LANGUAGE DerivingVia #-}

-- | The 10x's tasks as the log leaves them: the graph of work and the 10x's notes on it.
module Facts.Workgraph.Data.Derived.TaskWork (
    TaskWork,
    Notes (..),
    PlanDraft (..),
) where

import Data.Map.Strict (Map)
import Engine.Plan.Work (Work)
import Facts.Workgraph.Data.Stored.TaskState (TaskState)
import GHC.Generics (Generic, Generically (..))
import Shared.Stored.StepArtifact (Sha, Task, TaskId, Url)

type TaskWork = Work TaskId Task TaskState Notes

-- | The 10x's own facts of a breakdown, beside the graph's.
data Notes = Notes
    { held :: [(TaskId, Url)]
    -- ^ The CI wakes held, oldest first.
    , heads :: Map TaskId Sha
    -- ^ The commit each task's branch was last seen at: a task never seen is absent.
    , draft :: PlanDraft
    }
    deriving stock (Eq, Generic, Show)
    deriving (Semigroup, Monoid) via Generically Notes

{- | Whether the plan is open to the breakdown step's tasks: drafted there
until @breakdown.done@ closes it. A closed plan is in force, or none is
yet: the breakdown step's next task starts a fresh one.
-}
data PlanDraft = Drafting | Closed
    deriving stock (Eq, Show)

-- | A draft on either side keeps the plan open.
instance Semigroup PlanDraft where
    Drafting <> _ = Drafting
    Closed <> other = other

instance Monoid PlanDraft where
    mempty = Closed
