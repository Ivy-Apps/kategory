-- | How much a ruling or a decision weighs, the order that gives, and the words a ruling's line opens with.
module Engine.Run.Stored.Weight (
    Weight (..),
    byWeight,
    rulingPrefix,
) where

import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)

{- | How much a ruling or a decision matters to the user: an 'Important' one is
a call the user would want to see, so it is listed first, and an important
ruling is bold in the PR body. It never holds a merge.
-}
data Weight = Routine | Important
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The items, 'Important' ones first, each weight in the order given.
byWeight :: (a -> Weight) -> [a] -> [a]
byWeight weightOf = sortOn (Down . weightOf)

-- | How a ruling line of this weight opens: a hand-back's reader finds an 'Important' one by it.
rulingPrefix :: Weight -> Text
rulingPrefix = \case
    Routine -> "Ruling "
    Important -> "Ruling IMPORTANT "
