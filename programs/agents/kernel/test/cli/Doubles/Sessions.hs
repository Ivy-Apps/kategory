-- | Sessions in the states a test gives them.
module Doubles.Sessions (runSessionsScripted) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Effectful (Eff)
import Effectful.Dispatch.Dynamic (interpret)
import Effects.Sessions (SessionState (CannotTell), Sessions (..))
import State.Protocol.LiveSessions (LiveSessions)
import State.Run.Event (SessionId)

-- | Each session in its state, nobody can tell of one not listed; and all that run.
runSessionsScripted ::
    [(SessionId, SessionState)] ->
    Either Text LiveSessions ->
    Eff (Sessions : es) a ->
    Eff es a
runSessionsScripted states live = interpret $ \_ -> \case
    StateOf session ->
        pure
            (fromMaybe (CannotTell "no such session is scripted") (lookup session states))
    Live -> pure live
