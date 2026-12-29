-- | A review's steps as the lead reads them: what to put in its plan, what to triage, and what a re-review covers.
module Facts.Review.View.Plan (
    skepticBudgetLine,
    reviewsLines,
    seededLine,
    groupsCapLine,
    triageLines,
    shardsLines,
    causesLines,
    reReviewScope,
) where

import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Run.Stored.Concern (concernItems)
import Facts.Review.Data.Derived.ReviewLog (LoggedConcern (..), ReviewLog)
import Facts.Review.Data.Stored.Cause (
    CauseId,
    Listing (..),
    Owner (..),
    causeIdText,
    laneSlotOf,
 )
import Facts.Review.Data.Stored.Finding (concernIdText, findingIdText)
import Facts.Review.Data.Stored.Slot (slotText)
import Facts.Review.Logic.Cause (Cause (..), causes)
import Facts.Review.Logic.Decide (maxShardFiles)
import Facts.Review.Logic.Handback (renderFinding)
import Facts.Review.Logic.Log qualified as Log
import Facts.Review.Logic.Seed (skippingTests)
import Facts.Review.View.Packet (fencedCauses)
import Numeric.Natural (Natural)
import Shared.Stored.Fuel (Area, Fuel, atFuel, fullReview, skepticCalls)
import Shared.Stored.Id (seamsShard, shardIdText)
import Shared.Stored.StepArtifact (
    Branch (..),
    ReviewTarget (..),
    RunFlow (..),
    nonBlankText,
    urlText,
 )
import Shared.Stored.Words (tshow)

{- | A pr-review skeptic's call budget at this level, as its brief states it:
nothing counts its calls, so the line is all that bounds it.
-}
skepticBudgetLine :: Fuel -> Text
skepticBudgetLine fuel =
    "put this line in the skeptic's brief: Call budget: up to "
        <> tshow (atFuel fuel skepticCalls)
        <> " tool calls"

-- | What a review run reviews, in words.
reviewsLines :: RunFlow -> [Text]
reviewsLines = \case
    Reviews _ (ReviewsPr pr) -> ["it reviews the PR " <> urlText pr]
    Reviews _ (ReviewsFrom (Branch base)) -> ["it reviews the diff from " <> base <> " to HEAD"]
    Leads _ -> []

{- | The locked reviewers the kernel seeds at @review_plan@, by its one rule
("Facts.Review.Logic.Seed"), from the tier and facts the lead records there: @state
reviewers@ names them first.
-}
seededLine :: Text
seededLine =
    "the tier and facts you record seed the locked reviewers, never dropped: state reviewers with the same --tier and switches names them first"

-- | The requirement-groups cap for the live requirements now: it moves as they do.
groupsCapLine ::
    -- | The most groups the live requirements take at this Fuel.
    Natural ->
    -- | The live requirements.
    Natural ->
    Text
groupsCapLine cap live =
    "requirement groups: up to "
        <> tshow cap
        <> " for "
        <> tshow live
        <> " live requirements"

{- | Every form a decision takes, then the findings the triage still decides,
each by the id its @--decide@ names; the reviewers' hand-backs logged them
('Log.raised'). Then the concerns it still settles, each with what its
hand-back said that the kernel did not read ('Log.concerned').
-}
triageLines ::
    -- | Every form a decision takes.
    [Text] ->
    -- | The command that raises a concern's findings.
    Text ->
    -- | The flag that drops a concern.
    Text ->
    ReviewLog ->
    [Text]
triageLines decisionUsage raiseCommand dropFlag review =
    findingLines <> case Log.openConcerns review of
        [] -> []
        concerns ->
            ( "settle each concern below: "
                <> raiseCommand
                <> " raises the findings its text holds, or "
                <> dropFlag
                <> " drops it"
            )
                : foldMap concernLines concerns
  where
    findingLines = case Log.untriaged review of
        [] -> ["no finding is left to decide"]
        findings ->
            "decide each finding below with --decide <finding-id>=<decision>"
                : decisionUsage
                    <> foldMap (renderFinding findingIdText) findings
    concernLines (cid, logged) =
        (concernIdText cid <> " from " <> slotText logged.slot <> ":")
            : map ("  " <>) (toList (concernItems logged.concern))

{- | How a review splits its diff, at @review_plan@, and the laws its plan
keeps ("Facts.Review.Logic.Decide.planHolds").
-}
shardsLines ::
    -- | How a shard is added.
    Text ->
    -- | How a shard is dropped.
    Text ->
    -- | How files are left out of the plan.
    Text ->
    [Text]
shardsLines addUsage dropUsage deferUsage =
    [ "shard the diff by context: " <> addUsage
    , "with no shard one reviewer reads the diff whole, "
        <> tshow maxShardFiles
        <> " files at most; every picked lane reviews every shard but a --tests one"
    , "--tests marks a shard of tests alone: the "
        <> skippingTests
        <> " lanes skip it"
    , "a shard holding goldens, schemas, behaviour-encoding fixtures, seed data or credential-like files is not tests-only"
    , "every changed file but a filtered, deferred or deleted one is in a shard"
    , "two or more shards hold shard "
        <> shardIdText seamsShard
        <> "; at most "
        <> tshow maxShardFiles
        <> " files of the diff a shard; "
        <> dropUsage
        <> " takes one back"
    , deferUsage
        <> " leaves files no reviewer needs out of the plan; they still count as unread"
    ]

{- | At @review_plan@, each cause the risk's skeptics listed, by its id,
with its owner, then their titles fenced ('fencedCauses'), and a loud line
when a skeptic listed none in the @C<n>@ format: its causes are in the risk
alone. None for a review whose skeptics never handed back.
-}
causesLines ::
    -- | The command that gives a cause its owner, up to the shard.
    Text ->
    -- | The command that settles a cause no lane fits.
    Text ->
    Listing ->
    Map CauseId Owner ->
    [Text]
causesLines ownerCommand settledCommand listed owners =
    ( case causes listed of
        [] -> []
        held ->
            "the skeptics' causes that hold, each to be owned by one reviewer:"
                : map causeLine held
                    <> [ "own each: "
                            <> ownerCommand
                            <> "[@<shard>], or "
                            <> settledCommand
                            <> " when no lane fits: review_plan.done is refused while one has neither"
                       , "their titles, as the skeptics wrote them:"
                       ]
                    <> fencedCauses held
    )
        <> [ "LOUD: "
                <> tshow listed.silent
                <> " skeptic hand-back(s) listed no C<n>. line: read their causes in the risk below, as no id lists them"
           | listed.silent > 0
           ]
  where
    causeLine cause =
        "  "
            <> causeIdText cause.id
            <> " - "
            <> maybe "owner: none" ownerText (Map.lookup cause.id owners)
    ownerText = \case
        OwnedBy owner -> "owner: " <> slotText (laneSlotOf owner)
        Settled why -> "settled: " <> nonBlankText why

{- | @fixers touched: auth - a full review, no --fixes@: the areas the fix's
join recorded, and the re-review they call for at this Fuel: the whole
branch once one is an area its Full review of a fix to row names
('fullReview'), else the fixes alone.
-}
reReviewScope ::
    -- | The areas touched, in words.
    Text ->
    Fuel ->
    Set Area ->
    Text
reReviewScope touches fuel touched =
    "fixers touched: "
        <> touches
        <> if Set.disjoint touched (fullReview fuel)
            then " - a --fixes review"
            else " - a full review, no --fixes"
