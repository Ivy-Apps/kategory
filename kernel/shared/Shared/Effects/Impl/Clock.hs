-- | This machine's clock, and waits that block the thread.
module Shared.Effects.Impl.Clock (
    runClockIO,
    sleepIO,
) where

import Control.Concurrent (threadDelay)
import Data.Time (NominalDiffTime, UTCTime (..), getCurrentTime)
import Effectful (Eff, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret, localSeqUnliftIO)
import Shared.Effects.Clock (Clock (..))
import System.Timeout (timeout)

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
