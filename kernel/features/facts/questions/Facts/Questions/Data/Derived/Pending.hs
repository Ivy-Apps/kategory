-- | A question not yet settled, and what it waits on.
module Facts.Questions.Data.Derived.Pending (
    Pending (..),
    Waits (..),
) where

import Facts.Questions.Data.Stored.Asking (Asking (..))
import Shared.Stored.Text (OneLine)

-- | A question asked and not yet ruled on, answered or ended by a stop.
data Pending = Pending {asking :: Asking, waits :: Waits}
    deriving stock (Eq, Show)

data Waits
    = -- | For this run to rule on it or forward it.
      ForTriage
    | -- | Forwarded, for the answer to come down.
      ForAnswer
    | -- | Parked, and why: for an answer later, which alone closes it.
      ForLater OneLine
    deriving stock (Eq, Show)
