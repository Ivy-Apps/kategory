-- | Which words of a packet stand in it a second time.
module Processes.Handover.Logic.Repeated (
    Words (..),
    standsIn,
) where

import Data.Char (isAlphaNum)
import Data.List (find, inits, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)

-- | A text of the packet, by what names it there.
data Words key = Words
    { key :: key
    , line :: Natural
    , text :: Text
    , goal :: Bool
    , whole :: Bool
    -- ^ Whether others may point at it: the packet prints it in full.
    }
    deriving stock (Eq, Show)

{- | Each text whose words are all in another, by the one to point at. The
longest stands, then the goal, then the oldest. What holds a text holds all
that stands in it, so the first that holds one is itself printed whole.
-}
standsIn :: (Ord key) => [Words key] -> Map key key
standsIn said =
    Map.fromList
        [ (one.key, over.key)
        | (before, one) <- zip (inits ordered) ordered
        , Just over <- [find (\other -> other.whole && one.text `isIn` other.text) before]
        ]
  where
    ordered =
        sortOn
            (\one -> (Down (Text.length one.text), not one.goal, one.line))
            [Words one.key one.line (Text.strip one.text) one.goal one.whole | one <- said]

-- | Whether the other text holds these words, cut at no word of its own.
isIn :: Text -> Text -> Bool
isIn part other
    | Text.null part = False
    | otherwise = any cutsNoWord (Text.breakOnAll part other)
  where
    cutsNoWord (before, from) =
        not (joins (Text.takeEnd 1 before) (Text.take 1 part))
            && not
                (joins (Text.takeEnd 1 part) (Text.take 1 (Text.drop (Text.length part) from)))
    joins a b = letter a && letter b
    letter one = not (Text.null one) && Text.all isAlphaNum one
