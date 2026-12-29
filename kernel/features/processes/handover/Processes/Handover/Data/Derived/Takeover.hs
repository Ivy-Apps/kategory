{- | Where the takeover of a run stands, read off its log
("Processes.Handover.Logic.Handout").
-}
module Processes.Handover.Data.Derived.Takeover (
    Takeover (..),
    PageDue (..),
) where

import Numeric.Natural (Natural)
import Shared.Stored.Id (SessionId)

data Takeover
    = {- | Handed over, and nobody took the run since. The session that led it
      until then, when the log knows it.
      -}
      NotTaken {leader :: Maybe SessionId}
    | {- | Taken over, and its taker has pages left. No session is a taker too:
      every caller with none is one.
      -}
      PagesDue {taker :: Maybe SessionId, page :: PageDue}
    | NothingDue
    deriving stock (Eq, Show)

-- | The page of a handover its taker gets next.
data PageDue = PageDue
    { takenAt :: Natural
    -- ^ The seq of the @taken_over@ line: every page is of the packet at that line.
    , number :: Natural
    -- ^ From 1. A binary that cuts fewer pages may have none of this number.
    , refused :: Bool
    -- ^ It was asked for and refused already.
    }
    deriving stock (Eq, Show)
