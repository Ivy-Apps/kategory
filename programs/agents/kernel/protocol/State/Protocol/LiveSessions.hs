-- | Every session a harness runs right now, as its session program told.
module State.Protocol.LiveSessions (
    LiveSessions (..),
    LiveSession (..),
    Activity (..),
) where

import Data.Text (Text)
import State.Artifact (AbsPath)
import State.Run.Event (SessionId)

{- | All of them: a session of this harness that is not here does not run. One
open in two processes is here twice.
-}
data LiveSessions = LiveSessions
    { root :: AbsPath
    {- ^ The harness's directory whose sessions these are. A session whose
    transcript lies elsewhere is not judged by them.
    -}
    , sessions :: [LiveSession]
    }
    deriving stock (Eq, Show)

data LiveSession = LiveSession
    { id :: SessionId
    , cwd :: AbsPath
    , activity :: Activity
    , title :: Maybe Text
    }
    deriving stock (Eq, Show)

data Activity
    = -- | Its turn is over, and it asked nothing.
      Resting
    | -- | Its turn is over, and this line of its last text asks.
      Asking Text
    | -- | At a dialog, of this kind.
      AtDialog Text
    | -- | Anything else it does: the kind the program gave, as @busy@.
      Working Text
    deriving stock (Eq, Show)
