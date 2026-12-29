{- | Which item a pull request is, and what an item's merge waits for. The hub,
the watch and the merge guard all ask here, so they give one answer.
-}
module Facts.Roadmap.Logic.Merge (
    itemOfPr,
    Holds (..),
    mergeHeld,
    sighted,
    lacking,
    finalHeads,
    unmergedNeeds,
    someOf,
) where

import Control.Applicative ((<|>))
import Data.Foldable (find)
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
import Facts.Roadmap.Data.Stored.Item (Item (..), ItemId, samePr)
import Shared.Stored.StepArtifact (PrAddress, Sha)

-- | The live item of this pull request. One in no item is outside the roadmap, which holds nothing of it.
itemOfPr :: PrAddress -> Roadmap -> Maybe ItemId
itemOfPr pr = fmap (.id) . find (any (samePr pr) . (.pr)) . items

-- | Whether the item's branch holds a commit. A read that failed is no answer: it is an error before this.
data Holds = Holds | Lacks
    deriving stock (Eq, Show)

{- | Why the item must not merge yet, if it must not: the items it needs
or whose code its branch holds come first, then the final heads of the latter.
An item the roadmap does not have is held by nothing here.
-}
mergeHeld :: (Sha -> Holds) -> Roadmap -> ItemId -> Maybe HeldWhy
mergeHeld branch roadmap item =
    (NeedsNotMerged <$> (unmergedNeeds roadmap =<< Work.lookupNode kind roadmap item))
        <|> (LacksHeads <$> someOf (lackedHeads branch roadmap item))

{- | What the watch logs of the item's pull request when GitHub says this. One
that GitHub would merge cannot while its branch lacks a final head. An item
that did not merge has no final head yet, so its branch lacks that too: a
logged 'CanMerge' never outlives the merge of a lower item.
-}
sighted :: (Sha -> Holds) -> Roadmap -> ItemId -> Seen -> Seen
sighted branch roadmap item = \case
    Merged -> Merged
    SeenUnmerged pr -> SeenUnmerged (lacking lacked pr)
  where
    lacked =
        lackedHeads branch roadmap item <> notMerged roadmap (basesOf roadmap item)

-- | What a pull request is while its branch lacks the final heads of these items: one that could merge cannot.
lacking :: Set ItemId -> UnmergedPr -> UnmergedPr
lacking lowers = \case
    CanMerge -> maybe CanMerge (Cannot . LacksHeadOf) (someOf lowers)
    Unfinished pending -> Unfinished pending
    Cannot why -> Cannot why
    Closed -> Closed

-- | The heads the item's branch must hold: the last one of each merged item it was built on.
finalHeads :: Roadmap -> ItemId -> Map ItemId Sha
finalHeads roadmap =
    Map.mapMaybe finalHead . Map.fromSet (progressOf roadmap) . basesOf roadmap
  where
    finalHead = \case
        Unmerged _ -> Nothing
        Landed landing -> Just landing.head

-- | The items that merge before this one, and did not yet: those it needs, and those whose code its branch holds.
unmergedNeeds :: Roadmap -> Item -> Maybe (NonEmpty ItemId)
unmergedNeeds roadmap item =
    someOf . notMerged roadmap $ item.after <> basesOf roadmap item.id

lackedHeads :: (Sha -> Holds) -> Roadmap -> ItemId -> Set ItemId
lackedHeads branch roadmap =
    Map.keysSet . Map.filter ((== Lacks) . branch) . finalHeads roadmap

-- | These items, or nothing where there is none.
someOf :: Set ItemId -> Maybe (NonEmpty ItemId)
someOf = nonEmpty . Set.toList
