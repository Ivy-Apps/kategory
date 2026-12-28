{- | What an item's merge waits for. The hub, the watch and the merge guard
all ask here, so they give one answer.
-}
module Facts.Roadmap.Logic.Merge (
    Holds (..),
    mergeHeld,
    sighted,
    finalHeads,
    unmergedNeeds,
) where

import Control.Applicative ((<|>))
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Data.Derived.Roadmap
import Facts.Roadmap.Data.Derived.Standing (HeldWhy (..))
import Facts.Roadmap.Data.Stored.Event (
    Seen (..),
    UnmergedPr (..),
    Why (..),
 )
import Facts.Roadmap.Data.Stored.Item (Item (..), ItemId)
import Shared.Stored.StepArtifact (Sha)

-- | Whether the item's branch holds a commit. A read that failed is no answer: it is an error before this.
data Holds = Holds | Lacks
    deriving stock (Eq, Show)

{- | Why the item must not merge yet, if it must not: the items it needs come
first, then the final heads of those it was built on. An item the roadmap
does not have is held by nothing here.
-}
mergeHeld :: (Sha -> Holds) -> Roadmap -> ItemId -> Maybe HeldWhy
mergeHeld branch roadmap item =
    (NeedsNotMerged <$> (unmergedNeeds roadmap =<< needs))
        <|> (LacksHeads <$> someOf (lackedHeads branch roadmap item))
  where
    needs = (.after) <$> Work.lookupNode kind roadmap item

{- | What the watch logs of the item's pull request when GitHub says this. One
that GitHub would merge cannot while its branch lacks a final head. An item
that did not merge has no final head yet, so its branch lacks that too: a
logged 'CanMerge' never outlives the merge of a lower item.
-}
sighted :: (Sha -> Holds) -> Roadmap -> ItemId -> Seen -> Seen
sighted branch roadmap item = \case
    Merged -> Merged
    SeenUnmerged pr -> SeenUnmerged $ case pr of
        CanMerge -> maybe CanMerge (Cannot . LacksHeadOf) (someOf lacked)
        Unfinished pending -> Unfinished pending
        Cannot why -> Cannot why
        Closed -> Closed
  where
    lacked =
        lackedHeads branch roadmap item <> unmerged roadmap (basesOf roadmap item)

-- | The heads the item's branch must hold: the last one of each merged item it was built on.
finalHeads :: Roadmap -> ItemId -> Map ItemId Sha
finalHeads roadmap =
    Map.mapMaybe finalHead . Map.fromSet (progressOf roadmap) . basesOf roadmap
  where
    finalHead = \case
        Unmerged _ -> Nothing
        Landed landing -> Just landing.head

-- | Those of the needed items that did not merge yet.
unmergedNeeds :: Roadmap -> Set ItemId -> Maybe (NonEmpty ItemId)
unmergedNeeds roadmap = someOf . unmerged roadmap

unmerged :: Roadmap -> Set ItemId -> Set ItemId
unmerged roadmap = Set.filter (not . hasMerged roadmap)

lackedHeads :: (Sha -> Holds) -> Roadmap -> ItemId -> Set ItemId
lackedHeads branch roadmap =
    Map.keysSet . Map.filter ((== Lacks) . branch) . finalHeads roadmap

-- | None once it merged: no head is asked for then.
basesOf :: Roadmap -> ItemId -> Set ItemId
basesOf roadmap item = case progressOf roadmap item of
    Unmerged underway -> bases underway
    Landed _ -> Set.empty

someOf :: Set ItemId -> Maybe (NonEmpty ItemId)
someOf = nonEmpty . Set.toList
