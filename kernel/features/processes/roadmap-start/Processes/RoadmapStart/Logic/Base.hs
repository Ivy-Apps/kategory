-- | What a start merges into the item's branch before its worktree is placed.
module Processes.RoadmapStart.Logic.Base (baseHeads, openHeads, openNeeds) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Facts.Roadmap.Api (
    Item (..),
    ItemId,
    Progress (..),
    Roadmap,
    Sighting (..),
    Underway (..),
    finalHeads,
    hasMerged,
    inOtherRepo,
    items,
    progressOf,
    seenClosed,
 )
import Shared.Stored.StepArtifact (PrAddress, Sha)

{- | The heads in the order they go in, main's tip given: the final head of each
merged item whose code the branch holds, the head of each open item it needs,
then main when an item it needs has merged or none is open. A squash leaves a
final head out of main, so with main first the same change would conflict.

A head already in the branch is named too: merging it again changes nothing.
An open item whose pull request was replaced, and not seen since, has no head
to name. Nor has one whose pull request is in another repository now: its
commits are not in this one to merge.
-}
baseHeads :: Sha -> Roadmap -> Item -> [Sha]
baseHeads main roadmap item =
    Map.elems
        (finalHeads roadmap item.id `Map.withoutKeys` elsewhere roadmap item.pr)
        <> Map.elems (openHeads roadmap item)
        <> [main | any (hasMerged roadmap) item.after || null (openNeeds roadmap item)]

{- | The open items the start builds on, each at the head it merges: what the log
names as its bases. One it was built on before is here too, as its branch may
hold the code of more items since.
-}
openHeads :: Roadmap -> Item -> Map ItemId Sha
openHeads roadmap =
    Map.mapMaybe (fmap (.head) . (.sighting)) . openNeeds roadmap

{- | The items it needs that did not merge, but for those whose pull request was
closed or is in another repository.
-}
openNeeds :: Roadmap -> Item -> Map ItemId Underway
openNeeds roadmap item =
    Map.mapMaybe openOne (Map.fromSet (progressOf roadmap) here)
  where
    here = item.after `Set.difference` elsewhere roadmap item.pr
    openOne = \case
        Unmerged underway | not (seenClosed underway) -> Just underway
        Unmerged _ -> Nothing
        Landed _ -> Nothing

-- | The items whose pull request is in another repository than this one.
elsewhere :: Roadmap -> Maybe PrAddress -> Set ItemId
elsewhere roadmap pr =
    Set.fromList
        [other.id | other <- items roadmap, inOtherRepo pr other.pr]
