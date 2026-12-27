{- | The wall clock every line written is stamped with, in whole milliseconds:
the store's time text holds no more ("Shared.Stored.Field"), so an event reads back
as it was stamped. It also waits, as a retry between attempts does.
-}
module Shared.Effects.Clock (
    Clock (..),
    now,
    sleep,
    within,
    runClockIO,
    sleepIO,
) where

import Control.Concurrent (threadDelay)
import Data.Time (NominalDiffTime, UTCTime (..), getCurrentTime)
import Effectful (
    Dispatch (Dynamic),
    DispatchOf,
    Eff,
    Effect,
    IOE,
    liftIO,
    (:>),
 )
import Effectful.Dispatch.Dynamic (interpret, localSeqUnliftIO, send)
import System.Timeout (timeout)

data Clock :: Effect where
    Now :: Clock m UTCTime
    Sleep :: NominalDiffTime -> Clock m ()
    Within :: NominalDiffTime -> m a -> Clock m (Maybe a)

type instance DispatchOf Clock = Dynamic

now :: (Clock :> es) => Eff es UTCTime
now = send Now

sleep :: (Clock :> es) => NominalDiffTime -> Eff es ()
sleep = send . Sleep

-- | What the action gives, or Nothing when it took longer: it is stopped then.
within :: (Clock :> es) => NominalDiffTime -> Eff es a -> Eff es (Maybe a)
within limit = send . Within limit

runClockIO :: (IOE :> es) => Eff (Clock : es) a -> Eff es a
runClockIO = interpret $ \env -> \case
    Now -> liftIO (milliseconds <$> getCurrentTime)
    Sleep d -> liftIO (sleepIO d)
    Within limit act ->
        localSeqUnliftIO env $ \unlift -> timeout (floor (limit * 1000000)) (unlift act)
  where
    milliseconds t =
        t {utctDayTime = fromInteger (floor (utctDayTime t * 1000)) / 1000}

{- | Blocks this thread for the duration, floored to the microsecond, for a
caller below the effect stack (the store's retry). A non-positive one returns
at once.
-}
sleepIO :: NominalDiffTime -> IO ()
sleepIO d = threadDelay (floor (d * 1000000))
