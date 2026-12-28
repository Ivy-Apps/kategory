-- | What "Data.List" leaves out.
module Shared.List (lastMaybe, repeated) where

import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)

lastMaybe :: [a] -> Maybe a
lastMaybe = listToMaybe . reverse

-- | The elements the list holds more than once, each once, in ascending order.
repeated :: (Ord a) => [a] -> [a]
repeated = Map.keys . Map.filter (> (1 :: Int)) . Map.fromListWith (+) . map (,1)
