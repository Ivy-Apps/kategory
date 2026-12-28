-- | A slice of a plan, and what happened to it.
module Facts.Workgraph.Data.Stored.Slice (
    Slice (..),
    SliceJob (..),
    SliceMove (..),
    SliceEnding (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Fuel (Area)
import Shared.Stored.Id (SliceId)
import Shared.Stored.LineCounts (LineCounts)
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.StepArtifact (NonBlank, Sha (..))

{- | A slice of an engineer's plan: its worker's brief, the slices whose
merged work it builds on, and its job.
-}
data Slice = Slice {id :: SliceId, deps :: [SliceId], brief :: NonBlank, job :: SliceJob}
    deriving stock (Eq, Show)

{- | What a slice's worker does: builds the plan's work, or fixes these
problems a review pick found. A fix slice holds rows and unmet requirements
only: the boundary refuses 'Failing', which no review pick names.
-}
data SliceJob = Builds | Fixes (NonEmpty Problem)
    deriving stock (Eq, Show)

-- | What happened to a slice's worker, or to the slice's work.
data SliceMove
    = -- | A worker was sent, briefed at this version of the slice.
      WorkerSent Natural
    | -- | The lead stopped the slice's running worker.
      WorkerStopped
    | {- | The slice's worker handed back for this version of its brief, its
      @Brief: v<n>@ line: a worker steered to a newer brief names that one.
      Beside it, the areas a fix slice's fixer said it touched, its
      @Touches:@ line: none when it named none, and always none for a slice
      that builds, whose review is never cut short.
      -}
      WorkerEnded Natural SliceEnding (Set Area)
    | {- | The lead merged the slice's branch into the PR branch: its head
      then, and what the slice's workers changed, from the first one's base
      to the last one's head; none when no worker's commits were recorded.
      -}
      SliceMerged Sha (Maybe LineCounts)
    | {- | The lead cut the slice's worktree here (@state slice worktree@):
      its workers work in it from here on.
      -}
      WorktreeCut AbsPath
    deriving stock (Eq, Show)

-- | How a slice's worker handed back its brief's version.
data SliceEnding
    = -- | @READY@: the version is done, its branch ready to merge.
      BriefDone
    | -- | @FAILED@ or @BLOCKED@: a retry of the version may follow.
      BriefFailed
    | {- | Handed over unfinished, its @Remaining:@ line saying what is left,
      or stopped on a question: a successor may follow.
      -}
      BriefHandedOver
    deriving stock (Eq, Show, Enum, Bounded)
