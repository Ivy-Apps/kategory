-- | The engineer's slices as the log leaves them: the graph of work, and where a slice stands in it.
module Facts.Workgraph.Data.Derived.SliceWork (
    SliceWork,
    Merged (..),
    Standing (..),
    Sending (..),
    Spent (..),
    Count (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Engine.Plan.Work (Work)
import Facts.Workgraph.Data.Stored.Slice (Slice)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (SliceId)
import Shared.Stored.StepArtifact (Sha)

{- | Its notes are each slice's worktree, as the lead last cut it
('WorktreeCut').
-}
type SliceWork = Work SliceId Slice Merged (Map SliceId AbsPath)

-- | The slice's branch merged into the PR branch, which was at this commit then.
newtype Merged = Merged Sha
    deriving stock (Eq, Show)

{- | Where a live slice stands, as the lead acts on it at @implement@. Its
brief's live version is 'Facts.Workgraph.Logic.Slice.liveVersion'.
-}
data Standing
    = -- | Its branch merged into the PR branch at this commit.
      MergedAt Sha
    | -- | A worker completed its live version: the lead merges its branch.
      Built
    | -- | A worker runs on its live version.
      RunsLive
    | -- | A worker runs on an older version: its brief changed since.
      RunsStale
    | -- | It waits on these slices to merge.
      Waits (NonEmpty SliceId)
    | -- | A worker may be sent to it now.
      Sendable Sending
    | -- | No worker may be sent to its live version at the run's Fuel.
      Spent Spent
    deriving stock (Eq, Show)

-- | The worker a slice takes now.
data Sending
    = -- | Its first.
      Fresh
    | {- | One for the live version after a worker took an older one, from
      that worker's commit.
      -}
      Rebriefed
    | -- | Another after a worker of the live version failed or was stopped.
      Retry Count
    | {- | Another after a worker of the live version handed it over
      unfinished, from its commit.
      -}
      Successor Count
    deriving stock (Eq, Show)

-- | Which cap of the live version is spent, and its size at the run's Fuel.
data Spent = RetriesOut Natural | SuccessorsOut Natural | AttemptsOut Natural
    deriving stock (Eq, Show)

-- | The how-manyth retry or successor this one is, of the cap at the run's Fuel.
data Count = Count {nth :: Natural, cap :: Natural}
    deriving stock (Eq, Show)
