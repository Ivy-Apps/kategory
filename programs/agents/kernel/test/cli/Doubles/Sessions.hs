-- | Sessions in the states a test gives them.
module Doubles.Sessions (runSessionsScripted) where

import Data.Maybe (fromMaybe)
import Effectful (Eff)
import Effectful.Dispatch.Dynamic (interpret)
import Effects.Sessions (SessionState (CannotTell), Sessions (..))
import State.Run.Event (SessionId)

-- | Each session in its state; nobody can tell of one not listed.
runSessionsScripted ::
    [(SessionId, SessionState)] -> Eff (Sessions : es) a -> Eff es a
runSessionsScripted states = interpret $ \_ (StateOf session) ->
    pure
        (fromMaybe (CannotTell "no such session is scripted") (lookup session states))
