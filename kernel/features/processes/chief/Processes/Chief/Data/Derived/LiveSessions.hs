{- | The sessions a harness runs right now, as its session program told.

No log gives this listing, though @Derived@ holds what a log gives. It sits here
because it is plain data the kernel never saves: @Stored@ would call it saved,
and in @Logic@ the double of the sessions could not import it.
-}
module Processes.Chief.Data.Derived.LiveSessions (
    Listing (..),
    LiveSessions (..),
    LiveSession (..),
    Activity (..),
) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (SessionId)

-- | What the program could tell. Only a 'Whole' one proves that a session does not run.
data Listing
    = Whole LiveSessions
    | -- | Why not all are told, and those that are: none when it gave no answer.
      Partial Text [LiveSession]
    deriving stock (Eq, Show)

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
    , activity :: Activity
    , title :: Maybe Text
    , since :: Maybe UTCTime
    -- ^ When it began to do this, if the harness recorded it.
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
