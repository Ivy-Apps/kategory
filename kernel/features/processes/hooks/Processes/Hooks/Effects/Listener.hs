{- | @state listener@: an OTLP/HTTP logs endpoint on 127.0.0.1, where Claude
Code exports each model request; each lands one @otel@ row in the run store.
"Processes.Hooks.Logic.Listener" decides each answer. Each batch opens the store
leaving another kernel's projections alone ('App.Effects.Impl.Log.appendedIO'), as its rows go to
a permanent table. A newer kernel's schema answers 503 and stops it, and its next start
runs the new binary.
-}
module Processes.Hooks.Effects.Listener (
    Listener (..),
    Ended (..),
    listen,
    idleAfter,
) where

import Data.Time (NominalDiffTime)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)
import Effectful.Exception (IOException)
import Engine.Store.Open (OpenRefusal)
import Processes.Hooks.Data.Derived.Port (Port)

data Listener :: Effect where
    -- | Serves until it stops, and says why.
    Listen :: Port -> Listener m Ended

type instance DispatchOf Listener = Dynamic

-- | Why a listener stopped.
data Ended
    = -- | No request came for the idle wait 'Processes.Hooks.Effects.Impl.Listener.runListenerIO' was given.
      Idled
    | -- | The port is taken, or not ours to bind.
      Unbound IOException
    | -- | A batch's store open refused, as at a newer kernel's schema.
      StoreRefused OpenRefusal
    deriving stock (Show)

listen :: (Listener :> es) => Port -> Eff es Ended
listen = send . Listen

{- | Six hours with no request, far above the lead's 31 minute wake sleep:
a session idle longer falls back to its hook rows until its next start.
-}
idleAfter :: NominalDiffTime
idleAfter = 6 * 60 * 60
