{- | Where the takeover of a run stands, read off its log
("Processes.Handover.Logic.Handout").
-}
module Processes.Handover.Data.Derived.Takeover (
    Takeover (..),
    PageDue (..),
    Taking (..),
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

-- | What a session that resumes a run does to its takeover.
data Taking
    = -- | It takes the run over, and gets every page.
      Anew
    | -- | It took the run over last: it goes on, with the page it has due, if any.
      Again (Maybe PageDue)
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
