-- | A fake clock: it stands still until a sleep moves it on by exactly the duration.
module Shared.Testlib.Doubles.Clock (runClockFake, interceptingClock) where

import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (
    interpose,
    localSeqUnlift,
    passthrough,
    reinterpret,
 )
import Effectful.State.Static.Local (get, modify, runState)
import Shared.Effects.Clock (Clock (..))

-- | Starts at the given instant; the run returns the instant it ends at.
runClockFake :: UTCTime -> Eff (Clock : es) a -> Eff es (a, UTCTime)
runClockFake start = reinterpret (runState start) $ \env -> \case
    Now -> get
    Sleep d -> modify (addUTCTime (max 0 d))
    Within limit act -> do
        started <- get
        given <- localSeqUnlift env (\unlift -> unlift act)
        ended <- get
        pure (if diffUTCTime ended started > limit then Nothing else Just given)

{- | The clock as this handler answers: it takes each call, and the clock
below, to pass a call on to.
-}
interceptingClock ::
    (Clock :> es) =>
    (forall m b. (Clock m b -> Eff es b) -> Clock m b -> Eff es b) ->
    Eff es a ->
    Eff es a
interceptingClock handler = interpose $ \env -> handler (passthrough env)
