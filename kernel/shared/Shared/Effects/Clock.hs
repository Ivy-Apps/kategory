{- | The wall clock every line written is stamped with, in whole milliseconds:
the store's time text holds no more ("Shared.Stored.Field"), so an event reads back
as it was stamped. It also waits, as a retry between attempts does.
-}
module Shared.Effects.Clock (
    Clock (..),
    now,
    sleep,
    within,
) where

import Data.Time (NominalDiffTime, UTCTime (..))
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)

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
