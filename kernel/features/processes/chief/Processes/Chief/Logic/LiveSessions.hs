-- | The sessions a harness runs right now, as its session program told.
module Processes.Chief.Logic.LiveSessions (
    Listing (..),
    LiveSessions (..),
    LiveSession (..),
    Activity (..),
    tellOf,
) where

import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Time (UTCTime)
import Shared.Stored.Artifact (AbsPath, absPathText)
import Shared.Stored.Id (SessionId)
import System.FilePath (splitDirectories)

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

{- | Whether these would show a session with this transcript if it ran: not one of
another setup or harness, whose transcript lies elsewhere, or that has none.
-}
tellOf :: LiveSessions -> Maybe AbsPath -> Bool
tellOf live = any (`isBelow` live.root)

{- | By their names alone: a path that reaches the directory through a symlink
is not below it here.
-}
isBelow :: AbsPath -> AbsPath -> Bool
isBelow path dir =
    ".." `notElem` parts && splitDirectories (absPathText dir) `isPrefixOf` parts
  where
    parts = splitDirectories (absPathText path)
