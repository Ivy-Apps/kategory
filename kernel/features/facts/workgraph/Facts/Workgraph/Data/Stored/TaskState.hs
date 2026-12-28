-- | Where a task stands, and an edit of what it waits for.
module Facts.Workgraph.Data.Stored.TaskState (
    TaskState (..),
    DepsEdit (..),
) where

import Data.Set (Set)
import Data.Text (Text)
import Shared.Stored.StepArtifact (TaskId (..), Url (..))

-- | Where a task's PR stands; the child's own hand-back settles it otherwise.
data TaskState
    = InCi Url
    | InReview Url
    | Merged Url
    | -- | A round's PR, left open on purpose: settled, and no merge awaited.
      Kept Url
    | -- | Another round on this PR, asked of a task in review, kept or merged: open until its child's READY keeps it.
      Round Url
    | -- | Set aside, and why: a parked task counts as settled.
      Parked Text (Maybe Url)
    | {- | Done as the run's rules define it, its PR left open: settled, not
      merged, and no merge awaited.
      -}
      Delivered Url
    deriving stock (Eq, Show)

{- | What a base change does to the task's dependencies: keeps them, or
sets them to these, none to many.
-}
data DepsEdit = DepsKept | DepsSet (Set TaskId)
    deriving stock (Eq, Show)
