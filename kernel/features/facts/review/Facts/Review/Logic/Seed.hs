{- | The rule that seeds a review run's locked reviewers: from the run's
Fuel, the tier and the diff's facts the review-lead records at @review_plan@, and
how many requirement groups it draws. The one place it lives:
the review-lead reads the set off the run, never this rule.
-}
module Facts.Review.Logic.Seed (
    Tier (..),
    Sweep (..),
    tierText,
    tierChoices,
    sweepOf,
    tierNamed,
    DiffFacts (..),
    Tiered (..),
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
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Stored.Reviewer (
    Depth (..),
    Lane (..),
    LockedReviewer (..),
    ReviewerId (..),
    lockedText,
 )
import Numeric.Natural (Natural)
import Shared.Stored.Fuel (Fuel (..), PerFuel, always)

{- | How much a diff risks, as the review-lead judges it. Only a docs-only
diff gets the blockers sweep, so only it carries the sweep's result.
-}
data Tier = DocsOnly Sweep | Code | Sensitive
    deriving stock (Eq, Show)

-- | What the docs-only blockers sweep found.
data Sweep = SweepClean | SweepHit
    deriving stock (Eq, Show, Enum, Bounded)

-- | As @state record review_plan.done@ takes it.
tierText :: Tier -> Text
tierText = \case
    DocsOnly _ -> "docs-only"
    Code -> "code"
    Sensitive -> "sensitive"

-- | Every tier's name, as a usage line offers them: @a|b|c@.
tierChoices :: Text
tierChoices = Text.intercalate "|" . map tierText . tiers $ SweepClean

-- | Every tier at this sweep; only a docs-only diff is swept.
tiers :: Sweep -> [Tier]
tiers sweep = [DocsOnly sweep, Code, Sensitive]

-- | What the tier's sweep found: only a docs-only diff is swept.
sweepOf :: Tier -> Sweep
sweepOf = \case
    DocsOnly sweep -> sweep
    Code -> SweepClean
    Sensitive -> SweepClean

{- | The tier of this name at this sweep, as a log reads it back. A tier
drops what it cannot carry: logs from before 'SweepOffDocs' was refused hold
a sweep hit off docs-only, which the seed rule ignored then too.
-}
tierNamed :: Sweep -> Text -> Maybe Tier
tierNamed sweep raw =
    lookup raw [(tierText tier, tier) | tier <- tiers sweep]

{- | What the review-lead read in the diff, each a fact it judges and the
kernel cannot: the diff changes the data model; it changes tests, or a
mutant survived.
-}
data DiffFacts = DiffFacts
    { changesModel :: Bool
    , changesTests :: Bool
    }
    deriving stock (Eq, Show)

-- | A diff's tier and its facts, as the review-lead records them at @review_plan@.
data Tiered = Tiered {tier :: Tier, facts :: DiffFacts}
    deriving stock (Eq, Show)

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
("Facts.Review.Data.Stored.Slot.readings"). A bug hides in detail, so a bug lane reads
one; the repo's rules and the tests read alike across files, so house-rules
and tests read two, and a big plan takes fewer slots.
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
