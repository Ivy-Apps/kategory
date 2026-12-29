-- | What the merge of two maps must keep.
module Shared.Testlib.Merge (leftWins) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Hedgehog (PropertyT, (===))

-- | The merge of two maps holds every key of either, a shared key's value the left one's.
leftWins ::
    (Ord k, Show k, Eq v, Show v) =>
    Map k v -> Map k v -> Map k v -> PropertyT IO ()
leftWins one other both = do
    Map.restrictKeys both leftKeys === one
    Map.withoutKeys both leftKeys === Map.withoutKeys other leftKeys
  where
    leftKeys = Map.keysSet one
