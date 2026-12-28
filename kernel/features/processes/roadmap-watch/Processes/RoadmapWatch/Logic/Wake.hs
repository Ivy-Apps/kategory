-- | Which standings of a roadmap item need chief.
module Processes.RoadmapWatch.Logic.Wake (wakesOf, wakeOf) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Facts.Roadmap.Api hiding (standing)
import Processes.RoadmapWatch.Data.Derived.Wake (Wake (..))
import Processes.RoadmapWatch.Logic.Sightings (Ancestry, trulyLacked)
import Shared.Stored.Id (SessionId)

{- | The items that need chief now, in the roadmap's order. It takes the time now,
that of each item's newest roadmap event, git's answers and the starts that ended.
-}
wakesOf ::
    UTCTime ->
    (ItemId -> Maybe UTCTime) ->
    Ancestry ->
    Map SessionId Ended ->
    Roadmap ->
    [Wake]
wakesOf now newest ancestry ended roadmap = mapMaybe wake (standings ended roadmap)
  where
    wake (item, stands) =
        wakeOf
            now
            (changed item.id)
            (trulyLacked ancestry roadmap item.id)
            item.id
            stands
    -- The event that added it is one, so every item has a time.
    changed = fromMaybe now . newest

{- | The wake of an item that stands so, if chief has something to do for it.
It takes the time now, that of the item's newest roadmap event, and the items
whose final head its branch lacks on a real answer.
-}
wakeOf :: UTCTime -> UTCTime -> Set ItemId -> ItemId -> Standing -> Maybe Wake
wakeOf now newest lacked item standing =
    wake <$> reasonOf (now `diffUTCTime` newest) lacked standing
  where
    wake reason =
        Wake {item, standing, key = "roadmap_item" :| itemIdText item : reason}

{- | What the item waits for chief with, as its key says it. Stored for good by
its digest: a change to a word opens every such item again.
-}
reasonOf :: NominalDiffTime -> Set ItemId -> Standing -> Maybe [Text]
reasonOf quiet lacked = \case
    Done -> Nothing
    Deploying
        | quiet >= deployOverdue -> Just ["deploying"]
        | otherwise -> Nothing
    DeployDue -> Just ["deploy_due"]
    -- Chief parked these itself.
    Parked (ByUserStep _) -> Nothing
    Parked (ByFailure (SaidFailed _)) -> Nothing
    Parked (ByFailure ClosedUnmerged) -> Just ["closed"]
    Parked (ByFailure OutOfStarts) -> Just ["out_of_starts"]
    -- The lower item's own close wakes chief.
    Held (BaseClosed _) _ -> Nothing
    Held (MergeHeld (NeedsNotMerged _)) _ -> Nothing
    Held (MergeHeld (LacksHeads _)) AtWork -> Nothing
    -- The log says so of a lower item before anyone read the branch.
    Held (MergeHeld (LacksHeads lowers)) (Idle _)
        | all (`Set.member` lacked) lowers -> Just ("lacks_heads" : idTexts lowers)
        | otherwise -> Nothing
    InReview _ _ -> Nothing
    MergeFirst -> Just ["merge_first"]
    NoDraftPr -> Just ["no_draft_pr"]
    Building AtWork -> Nothing
    Building (Idle (WaitsFor _)) -> Nothing
    Building (Idle (OnBranchesOf lowers)) -> Just ("building" : idTexts lowers)
    Waiting _ -> Nothing
    Ready lowers -> Just ("ready" : idTexts lowers)

-- | How long a deploy may take before chief looks at it.
deployOverdue :: NominalDiffTime
deployOverdue = 30 * 60

idTexts :: (Foldable f) => f ItemId -> [Text]
idTexts = map itemIdText . toList
