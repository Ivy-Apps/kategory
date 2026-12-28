{- | How a review groups its live requirements, and a pick its problems: how
many groups at most, and what makes them a partition.
-}
module Facts.Requirements.Logic.Grouping (
    requirementGroups,
    groupSize,
    balancedCeiling,
    lowCeiling,
    GroupingRefusal (..),
    partition,
    cappedPartition,
) where

import Control.Monad (when)
import Data.Foldable (toList, traverse_)
import Data.List (genericLength)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set (Set)
import Data.Set qualified as Set
import Numeric.Natural (Natural)
import Shared.List (repeated)
import Shared.Stored.Fuel (PerFuel (..))

{- | How many requirement groups a review of @n@ live requirements draws at
most, by Fuel: one group per 'groupSize' requirements, rounded up, at Max;
no more than 'balancedCeiling' at Balanced; 'lowCeiling' at Low. Never
below one, so every level allows a group for any @n@ and each level allows
at least the one below.
-}
requirementGroups :: Natural -> PerFuel Natural
requirementGroups n =
    PerFuel
        { low = lowCeiling
        , balanced = min balancedCeiling perSize
        , max = perSize
        }
  where
    perSize = max 1 ((n + groupSize - 1) `div` groupSize)

-- | The live requirements one group holds at Max, before rounding up.
groupSize :: Natural
groupSize = 5

-- | The most requirement groups Balanced draws, whatever the count.
balancedCeiling :: Natural
balancedCeiling = 4

-- | The most requirement groups Low draws, whatever the count.
lowCeiling :: Natural
lowCeiling = 1

{- | Why groups are refused as a partition of a set: a review's
requirement groups of the live requirements, or a pick's fix slices of
the problems it picked.
-}
data GroupingRefusal k
    = -- | Members of no element of the set: unknown, dropped or never picked.
      NotLive (NonEmpty k)
    | -- | Members in more than one group, or twice in one.
      Overlapping (NonEmpty k)
    | -- | Elements of the set in no group.
      Ungrouped (NonEmpty k)
    | -- | More groups than the cap: the count, then the cap.
      TooManyGroups Natural Natural
    deriving stock (Eq, Show)

-- | The groups 'partition' the set, and number no more than the cap.
cappedPartition ::
    (Ord k) => Natural -> Set k -> [NonEmpty k] -> Either (GroupingRefusal k) ()
cappedPartition cap whole groups = do
    partition whole groups
    when (count > cap) $ Left (TooManyGroups count cap)
  where
    count = genericLength groups

{- | The groups partition the set: each element in exactly one group, every
member of a group an element. An empty set and no group is a partition.
-}
partition :: (Ord k) => Set k -> [NonEmpty k] -> Either (GroupingRefusal k) ()
partition whole groups = do
    refuseAny NotLive (Set.toAscList (Set.difference members whole))
    refuseAny Overlapping (repeated grouped)
    refuseAny Ungrouped (Set.toAscList (Set.difference whole members))
  where
    refuseAny refusal = traverse_ (Left . refusal) . NonEmpty.nonEmpty
    grouped = foldMap toList groups
    members = Set.fromList grouped
