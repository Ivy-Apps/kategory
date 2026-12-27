-- | How much a ruling weighs, and the words its line opens with.
module Engine.Run.Stored.Weight (
    Weight (..),
    rulingPrefix,
) where

import Data.Ord (Down (..))
import Data.Text (Text)
import GHC.Records (HasField (..))

{- | How much a ruling matters to the user: an 'Important' one is a call the
user would want to see, so it is listed first and bold in the PR body. It
never holds a merge.
-}
data Weight = Routine | Important
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | How a ruling line of this weight opens: a hand-back's reader finds an 'Important' one by it.
rulingPrefix :: Weight -> Text
rulingPrefix = \case
    Routine -> "Ruling "
    Important -> "Ruling IMPORTANT "
