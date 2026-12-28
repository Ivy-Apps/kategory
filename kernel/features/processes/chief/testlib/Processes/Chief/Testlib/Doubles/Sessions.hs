-- | Sessions in the states a test gives them.
module Processes.Chief.Testlib.Doubles.Sessions (runSessionsScripted) where

import Data.Maybe (fromMaybe)
import Effectful (Eff)
import Effectful.Dispatch.Dynamic (interpret)
import Processes.Chief.Data.Derived.LiveSessions (Listing)
import Processes.Chief.Data.Stored.Event (Address (..))
import Processes.Chief.Effects.Sessions (
    Reach (..),
    SessionState (..),
    Sessions (..),
 )
import Shared.Stored.Id (SessionId (..))

{- | Each session in its state, nobody can tell of one not listed; and those that
run. One that runs takes messages at @uds:/<its id>@.
-}
runSessionsScripted ::
    [(SessionId, SessionState)] ->
    Listing ->
    Eff (Sessions : es) a ->
    Eff es a
runSessionsScripted states live = interpret $ \_ -> \case
    StateOf session -> pure (stateOf session)
    ReachOf session -> pure $ case stateOf session of
        Dead -> Gone
        CannotTell why -> Unreached why
        Idle -> reachedAt session
        AtWork _ -> reachedAt session
    Live -> pure live
  where
    stateOf session =
        fromMaybe (CannotTell "no such session is scripted") (lookup session states)
    reachedAt (SessionId session) = ReachedAt (Address ("uds:/" <> session))
