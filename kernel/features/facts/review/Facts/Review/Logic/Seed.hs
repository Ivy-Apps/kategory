{- | The rule that seeds a review run's locked reviewers: from the run's
Fuel, the tier and the diff's facts the review-lead records at @review_plan@, and
how many requirement groups it draws. The one place it lives:
the review-lead reads the set off the run, never this rule.
-}
module Facts.Review.Logic.Seed (
    TierRefusal (..),
    tieredBy,
    noFacts,
    factSwitches,
    GroupCount (..),
    reviewAgents,
    lockedReviewers,
    lockedNames,
    Reach (..),
    shardsPerReviewer,
    reachOf,
    readings,
    slotReads,
    plants,
    skippingTests,

    -- * For task owners: import these from their home, then drop them here
    DiffFacts (..),
    Sweep (..),
    Tier (..),
    Tiered (..),
    sweepOf,
    tierChoices,
    tierNamed,
    tierText,
) where

import Data.Foldable (find, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Stored.Reviewer (
    Depth (..),
    Lane (..),
    LockedReviewer (..),
    ReviewerId (..),
    laneText,
    lockedText,
    spawnable,
 )
import Facts.Review.Data.Stored.Shard (ShardScope (..))
import Facts.Review.Data.Stored.Slot (ShardRef (..))
import Facts.Review.Data.Stored.Tier (
    DiffFacts (..),
    Sweep (..),
    Tier (..),
    Tiered (..),
    sweepOf,
    tierChoices,
    tierNamed,
    tierText,
 )
import Numeric.Natural (Natural)
import Shared.Stored.Fuel (Fuel (..), PerFuel, always)
import Shared.Stored.Id (seamsShard)

-- | Why a tier and its switches name no 'Tiered'.
data TierRefusal
    = -- | No tier has this name.
      NoTier Text
    | -- | A sweep hit on a tier that is not docs-only: only docs-only is swept.
      SweepOffDocs
    deriving stock (Eq, Show)

{- | The tier of this name and the facts whose switches are on, each by
its name in 'factSwitches': how @review_plan.done@ and @state reviewers@ read them.
-}
tieredBy :: (Text -> Bool) -> Text -> Either TierRefusal Tiered
tieredBy on raw = case tierNamed sweep raw of
    Nothing -> Left (NoTier raw)
    Just tier
        | sweepOf tier /= sweep -> Left SweepOffDocs
        | otherwise -> Right (Tiered tier facts)
  where
    sweep = if switched HitSweep then SweepHit else SweepClean
    facts =
        DiffFacts
            { changesModel = switched ChangesModel
            , changesTests = switched ChangesTests
            }
    switched = on . switchText

-- | A diff with none of the facts.
noFacts :: DiffFacts
noFacts = DiffFacts False False

-- | The switch of each fact, as @review_plan.done@ and @state reviewers@ take them.
factSwitches :: [Text]
factSwitches = map switchText [minBound .. maxBound]

-- | A fact's switch: one per field of 'DiffFacts' and the tier's 'Sweep'.
data Switch = ChangesModel | ChangesTests | HitSweep
    deriving stock (Enum, Bounded)

switchText :: Switch -> Text
switchText = \case
    ChangesModel -> "changes-model"
    ChangesTests -> "changes-tests"
    HitSweep -> "sweep-hit"

-- | How many requirement groups the review-lead drew.
newtype GroupCount = GroupCount Natural
    deriving stock (Eq, Show)

{- | Where the review-lead gets its review agents at each level, as
'lockedReviewers' seeds them: @state reviewers@, plus one per requirement
group.
-}
reviewAgents :: PerFuel Text
reviewAgents = always "`state reviewers`, one per group"

{- | The locked reviewers, one per lane: house-rules on every review, the
align lane that judges the diff by the repo's rules, then the lanes gated by
Fuel, tier and facts. Low runs blockers alone on every tier, sensitive and
docs-only too: Fuel is the user's choice, so no tier buys a lane back.
Balanced's regressions reviewer runs only with no requirement group: the
first group's reviewer carries it.
-}
lockedReviewers ::
    Fuel -> Tier -> DiffFacts -> GroupCount -> NonEmpty LockedReviewer
lockedReviewers fuel tier facts (GroupCount groups) = HouseRules :| gated
  where
    gated = case fuel of
        Low -> [Blockers depth]
        Balanced -> balanced
        Max -> case tier of
            DocsOnly sweep -> swept sweep <> [DataModel]
            Code -> everyLane
            Sensitive -> everyLane
    balanced = case tier of
        DocsOnly sweep -> swept sweep <> changedModel
        Code -> codeRow
        Sensitive -> codeRow
    codeRow =
        [Blockers depth]
            <> [Regressions | groups == 0]
            <> changedModel
            <> [Tests | facts.changesTests]
    everyLane = [Blockers depth, Regressions, DataModel, Tests]
    changedModel = [DataModel | facts.changesModel]
    swept = \case
        SweepHit -> [Blockers Standard]
        SweepClean -> []
    depth = case tier of
        Sensitive -> Deep
        Code -> Standard
        DocsOnly _ -> Standard

-- | The locked reviewers named for the lead.
lockedNames :: NonEmpty LockedReviewer -> Text
lockedNames = Text.intercalate ", " . map lockedText . toList

{- | How many shards one reviewer reads: one, or two adjacent ones
('readings'). A bug hides in detail, so a bug lane reads one; the repo's
rules and the tests read alike across files, so house-rules and tests read
two, and a big plan takes fewer slots.
-}
data Reach = Single | Paired
    deriving stock (Eq, Show)

shardsPerReviewer :: Lane -> Reach
shardsPerReviewer = \case
    BlockersLane -> Single
    RegressionsLane -> Single
    HouseRulesLane -> Paired
    DataModelLane -> Single
    ScreamLane -> Single
    TestsLane -> Paired

-- | A reviewer's reach: its lane's, and a requirement group's one shard.
reachOf :: ReviewerId -> Reach
reachOf = \case
    LaneId lane -> shardsPerReviewer lane
    GroupId _ -> Single

{- | The shards each slot of this reach reads, over the plan's shards in
this order, the slot on the first: each shard alone, or for 'Paired' two
consecutive named ones together. 'seamsShard' and an odd last named shard
stay alone. Seams pairs with none and splits no pair, wherever the plan's
order puts it. Each shard sits in exactly one.
Derived, so slot ids and the store hold a slot's first shard alone.
-}
readings :: Reach -> [ShardRef] -> [NonEmpty ShardRef]
readings = \case
    Single -> map pure
    Paired -> paired
  where
    paired = \case
        first : rest
            | pairable first
            , (between, second : after) <- break pairable rest ->
                (first :| [second]) : map pure between <> paired after
        shard : rest -> pure shard : paired rest
        [] -> []
    pairable = \case
        Planned shard -> shard /= seamsShard
        WholeDiff -> False

{- | The shards a slot of this reach on this shard reads ('readings'): the
shard alone when no reading starts there, as for a slot planted before the
plan changed.
-}
slotReads :: Reach -> [ShardRef] -> ShardRef -> NonEmpty ShardRef
slotReads reach order shard =
    fromMaybe
        (pure shard)
        (find ((== shard) . NonEmpty.head) (readings reach order))

{- | Whether a lane of this reach starts slots on a shard of this scope: a
single lane ('skippingTests') skips a tests-only shard, a paired one reads
it beside its neighbour.
-}
plants :: ShardScope -> Reach -> Bool
plants scope reach = case (scope, reach) of
    (Whole, Single) -> True
    (Whole, Paired) -> True
    (TestsOnly, Single) -> False
    (TestsOnly, Paired) -> True

-- | The lanes a tests-only shard has no reviewer of ('plants'), as help and advice name them.
skippingTests :: Text
skippingTests =
    Text.intercalate
        ", "
        [ laneText lane
        | lane <- [minBound .. maxBound]
        , spawnable lane
        , not (plants TestsOnly (shardsPerReviewer lane))
        ]
