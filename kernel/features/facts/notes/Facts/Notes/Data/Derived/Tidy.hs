-- | What an agent asks @state tidy@ to change, as read from its lines.
module Facts.Notes.Data.Derived.Tidy (
    Choice (..),
    BadLine (..),
    Tidied (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Numeric.Natural (Natural)
import Shared.Repaired (Repaired)
import Shared.Stored.Text (Verbatim)
import Shared.Stored.Tier (Tier)

-- | One change, its items by their seqs in the log.
data Choice
    = Rank (NonEmpty Natural) Tier
    | -- | The item's tier, and the text that stands for it from here on.
      Fix Natural Tier Verbatim
    | -- | These items say the same as the last one, which stays and is none of them.
      Merge (NonEmpty Natural) Natural
    deriving stock (Eq, Show)

{- | Input that is no clear choice: as it was typed, why it was not read, and
what to type instead. A text over several lines is one 'BadLine'.
-}
data BadLine = BadLine {given :: Text, why :: Text, fix :: Text}
    deriving stock (Eq, Show)

-- | Every line that is not blank is in one of the two, each in the order typed.
data Tidied = Tidied {choices :: [Repaired Choice], badLines :: [BadLine]}
    deriving stock (Eq, Show)
