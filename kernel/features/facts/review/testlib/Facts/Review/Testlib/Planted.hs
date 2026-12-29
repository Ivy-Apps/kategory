-- | A review's reviewers planted from a test's literals.
module Facts.Review.Testlib.Planted (
    allWhole,
    api,
    g1,
    gid,
    group,
    groupsTo,
    planted,
    planting,
    r,
    seams,
    tests,
    ui,
    wholeOnly,
) where

import Control.Monad (foldM)
import Data.List.NonEmpty (NonEmpty (..))
import Engine.Plan.Work qualified as Work
import Facts.Review.Data.Derived.ReviewLog (OrderedShard (..))
import Facts.Review.Data.Derived.Work (ReviewerWork)
import Facts.Review.Data.Stored.Reviewer (
    Lane (TestsLane),
    Reviewer (..),
    ReviewerId (..),
 )
import Facts.Review.Data.Stored.Shard (ShardScope (Whole))
import Facts.Review.Data.Stored.Slot (
    Placed,
    ShardRef (..),
    Slot (..),
    wholeDiff,
 )
import Facts.Review.Logic.Evolve qualified as Reviewer
import Numeric.Natural (Natural)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Testlib.Spelled (fromRight', requirementId, shardId)

-- | The reviewers planted in order on the whole diff, from an empty plan.
planted :: [Reviewer] -> ReviewerWork
planted = planting . map wholeDiff

-- | The slots planted in order from an empty plan.
planting :: [Placed] -> ReviewerWork
planting =
    fromRight'
        . foldM (\work (n, placed) -> Reviewer.planted n placed work) Work.empty
        . zip [1 ..]

-- | Groups 1 to @n@, each of one requirement.
groupsTo :: Natural -> [Reviewer]
groupsTo n = [group k [k] | k <- [1 .. n]]

-- | A review's shards when it plans none: the whole diff alone.
wholeOnly :: NonEmpty OrderedShard
wholeOnly = allWhole (WholeDiff :| [])

-- | Shards in plan order, all of 'Whole' scope.
allWhole :: NonEmpty ShardRef -> NonEmpty OrderedShard
allWhole = fmap (`OrderedShard` Whole)

-- | Group @n@'s slot on the whole diff.
gid :: Natural -> Slot
gid n = Slot (GroupId n) WholeDiff

g1 :: Slot
g1 = gid 1

-- | The tests lane's reviewer.
tests :: ReviewerId
tests = LaneId TestsLane

api, ui, seams :: ShardRef
api = Planned (shardId "api")
ui = Planned (shardId "ui")
seams = Planned (shardId "seams")

group :: Natural -> [Natural] -> Reviewer
group n requirements = case map r requirements of
    first' : rest -> Grouped n (first' :| rest)
    [] -> error "a group reviews one requirement at least"

r :: Natural -> RequirementId
r = requirementId
