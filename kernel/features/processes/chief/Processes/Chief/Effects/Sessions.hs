{- | Which sessions run and whether one is at work, as the program the environment names in
@CHIEF_SESSIONS@ tells: the kernel knows no harness, and the program does.

The contract: @<program> alive <session id>@ exits 0 with one JSON line per
live process of the session, its state at @.activity.kind@ and, when it takes
messages, where at @.address@, and a line on stderr when it could not read some process, which may be the session's too;
exits 1 when it proved that none runs; anything else is "cannot tell".
@<program> live@ prints one JSON object, @{root, sessions}@, and exits 0 only
when it could judge every session: at any other exit @sessions@ holds those it
could judge, if it printed the object at all.
-}
module Processes.Chief.Effects.Sessions (
    Sessions (..),
    SessionState (..),
    sessionState,
    Reach (..),
    sessionReach,
    liveSessions,
) where

import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)
import Processes.Chief.Data.Derived.LiveSessions (Listing (..))
import Processes.Chief.Data.Stored.Event (Address)
import Shared.Stored.Id (SessionId (..))

data Sessions :: Effect where
    StateOf :: SessionId -> Sessions m SessionState
    ReachOf :: SessionId -> Sessions m Reach
    Live :: Sessions m Listing

type instance DispatchOf Sessions = Dynamic

data SessionState
    = -- | Proven: no process of the session runs.
      Dead
    | -- | It runs, and every process of it waits for a prompt.
      Idle
    | -- | It runs and is not idle: the kind the program gave, as @busy@.
      AtWork Text
    | -- | Nothing is proven, and why.
      CannotTell Text
    deriving stock (Eq, Show)

sessionState :: (Sessions :> es) => SessionId -> Eff es SessionState
sessionState = send . StateOf

-- | Whether a message can be sent to a session.
data Reach
    = -- | Proven: no process of the session runs.
      Gone
    | -- | Of the first of its processes that takes messages.
      ReachedAt Address
    | -- | It may run, but nobody can tell where it takes messages, and why.
      Unreached Text
    deriving stock (Eq, Show)

sessionReach :: (Sessions :> es) => SessionId -> Eff es Reach
sessionReach = send . ReachOf

-- | The sessions that run, as far as that can be told.
liveSessions :: (Sessions :> es) => Eff es Listing
liveSessions = send Live
