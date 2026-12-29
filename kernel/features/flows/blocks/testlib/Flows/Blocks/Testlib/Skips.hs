-- | Which states a run through a flow's graph can go around.
module Flows.Blocks.Testlib.Skips (skipsKept, pathTo) where

import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Engine.Graph.Graph (
    Edge (..),
    Node (..),
    OpenGraph (..),
    Place (..),
    outOf,
 )
import Engine.Graph.Step (EventName)
import Engine.Graph.Stored.StateName (StateName)

{- | Each kept state a run can bypass: none, by
#351's Keep law. A flow whose graph does not build skips them all.
-}
skipsKept :: Either e OpenGraph -> [StateName] -> [StateName]
skipsKept built kept = [name | name <- kept, either (const True) (`bypasses` name) built]

{- | A run at this level can reach the end without running a step of this
name: it takes a skip, which leaves the skipped step's state.
-}
bypasses :: OpenGraph -> StateName -> Bool
bypasses g name = isJust (pathTo without (At g.inPort) Out)
  where
    without = g {edges = Map.filterWithKey (\(from, _) _ -> from.name /= name) g.edges}

-- | The events of a shortest walk between two nodes, breadth first.
pathTo :: OpenGraph -> Node -> Node -> Maybe [EventName]
pathTo g from target = go (Set.singleton from) [(from, [])]
  where
    go _ [] = Nothing
    go seen ((node, walked) : queue)
        | node == target = Just (reverse walked)
        | otherwise =
            let next =
                    [ (edge.to, event : walked)
                    | At place <- [node]
                    , (event, edge) <- outOf place g.edges
                    , edge.to `Set.notMember` seen
                    ]
             in go (foldr (Set.insert . fst) seen next) (queue <> next)
