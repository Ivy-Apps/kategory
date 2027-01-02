-- | What sorting does to a logged line.
module Facts.Notes.Data.Stored.Retier (
    Retier (..),
    RankedBy (..),
) where

import Numeric.Natural (Natural)
import Shared.Stored.Text (Verbatim)
import Shared.Stored.Tier (Tier)

data Retier
    = -- | The line has this tier, and who chose it.
      Ranked Tier RankedBy
    | {- | The line has this tier and reads as this text from here on
      (@prov:wasRevisionOf@). The log keeps the words it was logged with.
      -}
      Fixed Tier Verbatim
    | {- | The line stands under the one logged at this seq, which says the
      same in newer or better words (@dcterms:isReplacedBy@), and has its tier.
      -}
      MergedUnder Natural
    deriving stock (Eq, Show)

-- | Who chose a tier.
data RankedBy
    = BySorting
    | -- | The last resort, which ranks all that is still unsorted by its kind alone.
      ByRest
    deriving stock (Bounded, Enum, Eq, Show)
