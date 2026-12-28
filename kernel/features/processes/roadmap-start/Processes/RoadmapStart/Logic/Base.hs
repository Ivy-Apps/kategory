-- | What a start merges into the item's branch before its worktree is placed.
module Processes.RoadmapStart.Logic.Base (baseHeads, openNeeds) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Facts.Roadmap.Api (
    Item (..),
    ItemId,
    Progress (..),
    Roadmap,
    Sighting (..),
    Underway (..),
    finalHeads,
    hasMerged,
    progressOf,
    seenClosed,
 )
import Shared.Stored.StepArtifact (Sha)

{- | The heads in the order they go in, main's tip given: the final head of each
merged item whose code the branch holds, the head of each open item it needs,
then main when an item it needs has merged or none is open. A squash leaves a
final head out of main, so with main first the same change would conflict.

A head already in the branch is named too: merging it again changes nothing.
An open item whose pull request was replaced, and not seen since, has no head
to name.
-}
baseHeads :: Sha -> Roadmap -> Item -> [Sha]
baseHeads main roadmap item =
    Map.elems (finalHeads roadmap item.id)
        <> mapMaybe sightedHead (Map.elems open)
        <> [main | any (hasMerged roadmap) item.after || null open]
  where
    open = openNeeds roadmap item
    sightedHead underway = (.head) <$> underway.sighting

-- | The items it needs that did not merge, but for those whose pull request was closed.
openNeeds :: Roadmap -> Item -> Map ItemId Underway
openNeeds roadmap item =
    Map.mapMaybe openOne (Map.fromSet (progressOf roadmap) item.after)
  where
    openOne = \case
        Unmerged underway | not (seenClosed underway) -> Just underway
        Unmerged _ -> Nothing
        Landed _ -> Nothing
