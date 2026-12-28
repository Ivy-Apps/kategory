-- | Where each item of the roadmap stands: exactly one answer per item, computed from the log and never saved.
module Facts.Roadmap.Data.Derived.Standing (
    Standing (..),
    Stopped (..),
    Failure (..),
    Hold (..),
    ClosedBase (..),
    HeldWhy (..),
    Review (..),
    Worker (..),
    Base (..),
    Ended (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Facts.Roadmap.Data.Stored.Event (Obstacle)
import Facts.Roadmap.Data.Stored.Item (ItemId)
import Shared.Stored.StepArtifact (NonBlank)

data Standing
    = Done
    | -- | Merged, and its deploy was asked for.
      Deploying
    | -- | Merged, and its deploy was not asked for yet.
      DeployDue
    | Parked Stopped
    | -- | Its merge waits for other items.
      Held Hold Worker
    | -- | Its pull request is ready for review, and chief cannot merge it now.
      InReview Review Worker
    | -- | Chief can merge it now.
      MergeFirst
    | NoDraftPr
    | -- | Started, and its pull request is not finished.
      Building Worker
    | -- | Never started: it waits for these items.
      Waiting (NonEmpty ItemId)
    | -- | It can have its first start, on the branches of these open items: none is main alone.
      Ready (Set ItemId)
    deriving stock (Eq, Show)

-- | What only a release moves on: the user's words for a step of theirs, a logged change for a failure.
data Stopped
    = ByUserStep NonBlank
    | ByFailure Failure
    deriving stock (Eq, Show)

data Failure
    = -- | Chief parked it, and why.
      SaidFailed NonBlank
    | -- | Its pull request was closed without a merge.
      ClosedUnmerged
    | -- | Too many of its starts ended without a finished pull request.
      OutOfStarts
    deriving stock (Eq, Show)

data Hold
    = -- | The pull requests of these items were closed without a merge, and their code is in its branch.
      BaseClosed (NonEmpty ClosedBase)
    | MergeHeld HeldWhy
    deriving stock (Eq, Show)

-- | A closed item whose code is in the branch. Each case has its own two ways out.
data ClosedBase
    = -- | It needs this item: start that again, or take its code out and then drop the link.
      DirectBase ItemId
    | -- | The code came along with another base: start that item again, or take its code out. There is no link to drop.
      InheritedBase ItemId
    deriving stock (Eq, Show)

-- | Why the merge guard refuses an item.
data HeldWhy
    = -- | It needs these items, or its branch holds their code, and they did not merge yet.
      NeedsNotMerged (NonEmpty ItemId)
    | -- | Its branch lacks the final head of these items, whose code it was built on.
      LacksHeads (NonEmpty ItemId)
    deriving stock (Eq, Show)

data Review
    = -- | A required check still runs.
      Checking
    | -- | Chief left it open at the head it has now, and why.
      OpenAsLeft NonBlank
    | MergeBlocked Obstacle
    deriving stock (Eq, Show)

-- | The engineer of an item with a pull request.
data Worker
    = AtWork
    | -- | None is at work, and what another start would build on.
      Idle Base
    deriving stock (Eq, Show)

data Base
    = -- | The open items whose branches it merges in, beside those its branch holds already. None is main alone.
      OnBranchesOf (Set ItemId)
    | WaitsFor (NonEmpty ItemId)
    deriving stock (Eq, Show)

-- | How the session of a start ended. One that did not end is at work.
data Ended
    = RunOver
    | -- | It died before it opened a run: this start never counts to the cap.
      NeverRan
    deriving stock (Bounded, Enum, Eq, Show)
