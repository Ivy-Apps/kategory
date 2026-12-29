-- | Which standings of a roadmap item need chief.
module Processes.RoadmapWatch.Logic.Wake (wakesOf, wakeOf, wakeKey) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Facts.Roadmap.Api hiding (standing)
import Processes.RoadmapWatch.Data.Derived.Wake (Wake (..), WakeReason (..))
import Processes.RoadmapWatch.Logic.Sightings (Ancestry, trulyLacked)
import Shared.Stored.Id (SessionId)

{- | The items that need chief now, in the roadmap's order. It takes the time now,
that of each item's newest roadmap event, git's answers, the items whose pull
request the log tells of as GitHub does ('settled'), each with when the older of
the two replies that agree on it was asked for, when the runs of the starts were
over, and the starts that ended.

An engineer may make its pull request ready, or push to it, and end before the
log tells of that. So a wake that such news would undo comes only for an item
settled by replies asked for since the last run of its starts was over. That may
be an older start's: a run can be reopened.
-}
wakesOf ::
    UTCTime ->
    (ItemId -> Maybe UTCTime) ->
    Ancestry ->
    Map ItemId UTCTime ->
    Map SessionId UTCTime ->
    Map SessionId Ended ->
    Roadmap ->
    [Wake]
wakesOf now newest ancestry settled runEnds ended roadmap =
    [ wake
    | (item, stands) <- standings ended roadmap
    , let lacked = trulyLacked ancestry roadmap item.id
    , Just wake <- [wakeOf now (changed item.id) lacked item.id stands]
    , isNothing item.pr
        || not (undoneByPr wake.reason)
        || any (`sinceEnd` item.id) (Map.lookup item.id settled)
    ]
  where
    -- The event that added it is one, so every item has a time.
    changed = fromMaybe now . newest
    sinceEnd asked = all (<= asked) . runEndsOf runEnds roadmap

-- | When the runs of the item's starts were over. A start that opened no run has none.
runEndsOf :: Map SessionId UTCTime -> Roadmap -> ItemId -> [UTCTime]
runEndsOf runEnds roadmap item = case progressOf roadmap item of
    Landed _ -> []
    Unmerged underway ->
        mapMaybe
            (\start -> Map.lookup start.session runEnds)
            (allStarts underway.starts)

{- | The wake of an item that stands so, if chief has something to do for it.
It takes the time now, that of the item's newest roadmap event, and the items
whose final head its branch lacks on a real answer.
-}
wakeOf :: UTCTime -> UTCTime -> Set ItemId -> ItemId -> Standing -> Maybe Wake
wakeOf now newest lacked item standing =
    Wake item <$> reasonOf (now `diffUTCTime` newest) lacked standing

{- | What makes it the same wake, its kind first. Stored for good by its digest: a
change to a word opens every such item again.
-}
wakeKey :: Wake -> NonEmpty Text
wakeKey wake =
    "roadmap_item" :| itemIdText wake.item : case wake.reason of
        DeployToAsk -> ["deploy_due"]
        DeployOverdue -> ["deploying"]
        ClosedWithoutMerge -> ["closed"]
        StartsSpent -> ["out_of_starts"]
        HeadsLacked lowers -> "lacks_heads" : idTexts lowers
        ToMergeFirst -> ["merge_first"]
        DraftPrMissing -> ["no_draft_pr"]
        EngineerGone lowers -> "building" : idTexts lowers
        ReadyToStart lowers -> "ready" : idTexts lowers

-- | Whether a pull request made ready, or a push to it, would end the standing behind it.
undoneByPr :: WakeReason -> Bool
undoneByPr = \case
    EngineerGone _ -> True
    StartsSpent -> True
    DeployToAsk -> False
    DeployOverdue -> False
    ClosedWithoutMerge -> False
    HeadsLacked _ -> True
    ToMergeFirst -> False
    DraftPrMissing -> False
    ReadyToStart _ -> False

-- | What the item waits for chief with.
reasonOf :: NominalDiffTime -> Set ItemId -> Standing -> Maybe WakeReason
reasonOf quiet lacked = \case
    Done -> Nothing
    Deploying
        | quiet >= deployOverdue -> Just DeployOverdue
        | otherwise -> Nothing
    DeployDue -> Just DeployToAsk
    -- Chief parked these itself.
    Parked (ByUserStep _) -> Nothing
    Parked (ByFailure (SaidFailed _)) -> Nothing
    Parked (ByFailure ClosedUnmerged) -> Just ClosedWithoutMerge
    Parked (ByFailure OutOfStarts) -> Just StartsSpent
    -- The lower item's own close wakes chief.
    Held (BaseClosed _) _ -> Nothing
    Held (MergeHeld (NeedsNotMerged _)) _ -> Nothing
    Held (MergeHeld (LacksHeads _)) AtWork -> Nothing
    -- The log says so of a lower item before anyone read the branch.
    Held (MergeHeld (LacksHeads lowers)) (Idle _)
        | all (`Set.member` lacked) lowers -> Just (HeadsLacked lowers)
        | otherwise -> Nothing
    InReview _ _ -> Nothing
    MergeFirst -> Just ToMergeFirst
    NoDraftPr -> Just DraftPrMissing
    Building AtWork -> Nothing
    Building (Idle (WaitsFor _)) -> Nothing
    Building (Idle (OnBranchesOf lowers)) -> Just (EngineerGone lowers)
    Waiting _ -> Nothing
    Ready lowers -> Just (ReadyToStart lowers)

-- | How long a deploy may take before chief looks at it.
deployOverdue :: NominalDiffTime
deployOverdue = 30 * 60

idTexts :: (Foldable f) => f ItemId -> [Text]
idTexts = map itemIdText . toList
