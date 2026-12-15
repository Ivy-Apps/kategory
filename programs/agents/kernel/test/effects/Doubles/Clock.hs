-- | A fake clock: it stands still until a sleep moves it on by exactly the duration.
module Doubles.Clock (runClockFake) where

import Data.Time (UTCTime, addUTCTime)
import Effectful (Eff)
import Effectful.Dispatch.Dynamic (reinterpret)
import Effectful.State.Static.Local (get, modify, runState)
import Effects.Clock (Clock (..))

-- | Starts at the given instant; the run returns the instant it ends at.
runClockFake :: UTCTime -> Eff (Clock : es) a -> Eff es (a, UTCTime)
runClockFake start = reinterpret (runState start) $ \_ -> \case
    Now -> get
    Sleep d -> modify (addUTCTime (max 0 d))
