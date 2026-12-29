-- | The kernel's entropy, which a new run's id is drawn from.
module Shared.Effects.Random (
    Random (..),
    randomBytes,
) where

import Data.ByteString (ByteString)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)

data Random :: Effect where
    RandomBytes :: Int -> Random m ByteString

type instance DispatchOf Random = Dynamic

randomBytes :: (Random :> es) => Int -> Eff es ByteString
randomBytes = send . RandomBytes
