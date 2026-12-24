-- | What "Data.List" leaves out.
module State.List (lastMaybe) where

import Data.Maybe (listToMaybe)

lastMaybe :: [a] -> Maybe a
lastMaybe = listToMaybe . reverse
