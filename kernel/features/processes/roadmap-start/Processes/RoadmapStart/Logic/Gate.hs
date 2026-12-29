{- | Whether chief may start an agent on a roadmap item. Every rule but
'mayBringNothing' is judged before the first merge.
-}
module Processes.RoadmapStart.Logic.Gate (
    mayStart,
    Planned (..),
    Cause (..),
    behindConflict,
    onlyConflicts,
    mayBringNothing,
    leadOn,
    Lead (..),
    StartRefusal (..),
) where

import Control.Monad (when)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Facts.Roadmap.Api (
    Base (..),
    Hold,
    Item (..),
    ItemId,
    Obstacle (..),
    Pending (..),
    Review (..),
    Roadmap,
    Role (..),
    Seen (..),
    Standing (..),
    Stopped,
    UnmergedPr (..),
    Why (..),
    Worker (..),
    basesOf,
 )
import Processes.RoadmapStart.Logic.Base (openNeeds)
import Shared.Github.PullRequest (PrBranches (..))
import Shared.Stored.StepArtifact (
    Branch,
    EpicName,
    NonBlank,
    PrAddress,
    epicOnBranch,
 )

-- | A start that may go on.
data Planned = Planned
    { pr :: PrAddress
    , onto :: Set ItemId
    -- ^ The open items whose branches it newly builds on.
    , cause :: Cause
    }
    deriving stock (Eq, Show)

-- | Why the item gets an agent now.
data Cause
    = FirstStart
    | -- | An earlier agent ended before the pull request was finished.
      EndedEarly
    | HeldBack Hold
    | -- | Chief left the finished pull request open, and why.
      KeptOpen NonBlank
    | Obstructed Obstacle
    deriving stock (Eq, Show)

data StartRefusal
    = -- | An earlier start's session did not end.
      StillAtWork
    | -- | No agent is at work, but a required check still runs.
      ChecksStillRun
    | -- | These items come first.
      NeedsFirst (NonEmpty ItemId)
    | HasNoPr
    | -- | Chief can merge it now: nothing is left to build.
      ReadyToMerge
    | IsParked Stopped
    | IsMerged
    | {- | Its pull request only conflicts with main, and main goes in once
      these open items merged: until then a start changes nothing.
      -}
      NothingToBring (NonEmpty ItemId)
    | -- | Its pull request is to the first branch, not to the second, the default one.
      TargetsOther Branch Branch
    | -- | A 10x builds an epic, and this head branch is no epic's.
      NoEpicBranch Branch
    deriving stock (Eq, Show)

-- | The start an item can have, by its pull request and where it stands.
mayStart :: Maybe PrAddress -> Standing -> Either StartRefusal Planned
mayStart pr = \case
    Ready lowers -> planned FirstStart lowers
    Building worker -> again EndedEarly worker
    Held hold worker -> again (HeldBack hold) worker
    InReview review worker -> case review of
        OpenAsLeft why -> again (KeptOpen why) worker
        MergeBlocked obstacle -> again (Obstructed obstacle) worker
        Checking -> Left $ case worker of
            AtWork -> StillAtWork
            Idle _ -> ChecksStillRun
    Waiting lowers -> Left (NeedsFirst lowers)
    NoDraftPr -> Left HasNoPr
    MergeFirst -> Left ReadyToMerge
    Parked stopped -> Left (IsParked stopped)
    DeployDue -> Left IsMerged
    Deploying -> Left IsMerged
    Done -> Left IsMerged
  where
    again cause = \case
        AtWork -> Left StillAtWork
        Idle (WaitsFor lowers) -> Left (NeedsFirst lowers)
        Idle (OnBranchesOf lowers) -> planned cause lowers
    -- A held item can lack a pull request, so its standing alone does not tell.
    planned cause lowers =
        maybe (Left HasNoPr) (\own -> Right (Planned own lowers cause)) pr

{- | The start of a pull request in conflict, for what it is seen as with the
conflict taken off, where that is work for an agent. The watch sights such a
pull request as conflicting alone.
-}
behindConflict :: Seen -> Planned -> Planned
behindConflict seen start = maybe start (\cause -> start {cause}) $ case seen of
    Merged -> Nothing
    SeenUnmerged pr -> case pr of
        Unfinished NeedsWork -> Just EndedEarly
        Unfinished ChecksRunning -> Nothing
        CanMerge -> Nothing
        Closed -> Nothing
        Cannot (LacksHeadOf _) -> Nothing
        Cannot (HasObstacle obstacle) -> case obstacle of
            ChangesRequested -> Just (Obstructed obstacle)
            Commented -> Just (Obstructed obstacle)
            Blocked -> Just (Obstructed obstacle)
            OtherBase -> Just (Obstructed obstacle)
            NotApproved -> Nothing
            Conflicting -> Nothing
            AgentAtWork -> Nothing

-- | Whether the conflict with main is all the log names as the cause.
onlyConflicts :: Cause -> Bool
onlyConflicts = \case
    Obstructed obstacle -> case obstacle of
        Conflicting -> True
        NotApproved -> False
        ChangesRequested -> False
        Commented -> False
        Blocked -> False
        OtherBase -> False
        AgentAtWork -> False
    FirstStart -> False
    EndedEarly -> False
    HeldBack _ -> False
    KeptOpen _ -> False

{- | Whether the start goes on though GitHub answered that the branch held every
head already. It does not where the conflict with main is its only cause and an
item it needs is open. A planned base not logged yet means an earlier start died
after its merges: this one finishes it.
-}
mayBringNothing :: Roadmap -> Item -> Planned -> Either StartRefusal ()
mayBringNothing roadmap item start =
    when
        (onlyConflicts start.cause && start.onto `Set.isSubsetOf` basesOf roadmap item.id)
        $ traverse_ (Left . NothingToBring) open
  where
    open = nonEmpty (Map.keys (openNeeds roadmap item))

-- | Who builds the item. A 10x builds it as the epic of its branch.
data Lead = LeadsPr | LeadsEpic EpicName
    deriving stock (Eq, Show)

-- | The item's lead, the repository's default branch given, or why the pull request's branches do not fit.
leadOn :: Branch -> PrBranches -> Role -> Either StartRefusal Lead
leadOn defaultBranch branches role
    | branches.base /= defaultBranch =
        Left (TargetsOther branches.base defaultBranch)
    | otherwise = case role of
        Engineer -> Right LeadsPr
        TenXEngineer ->
            maybe
                (Left (NoEpicBranch branches.head))
                (Right . LeadsEpic)
                (epicOnBranch branches.head)
