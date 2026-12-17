{- | The listener in a world with no network: no exporter ever posts to it,
so it idles out at once.
-}
module Doubles.Listener (runListenerIdle) where

import Effectful (Eff)
import Effectful.Dispatch.Dynamic (interpret)
import Effects.Listener (Ended (Idled), Listener (..))

runListenerIdle :: Eff (Listener : es) a -> Eff es a
runListenerIdle = interpret $ \_ (Listen _) -> pure Idled
