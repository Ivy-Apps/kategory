-- | What the backend tells the factory of the agents it serves.
module Processes.Factory.Data.Derived.Setup (Setup (..), OwnFolders (..), Tmux (..), Times (..)) where

import Data.Text (Text)
import Numeric.Natural (Natural)
import Processes.Factory.Data.Derived.Found (Names)
import Processes.Relay.Api (Command)
import Shared.Stored.Artifact (AbsPath)

data Setup = Setup
    { names :: Names
    , inside :: Command
    -- ^ Exit 0 in a pane of the terminal app, 1 outside one.
    , prepare :: AbsPath
    {- ^ Run with the folders to open, before any tab opens: exit 0 when a server
    may start in each. Its errors tell the user why not. Each @start@ runs it,
    with no folder too, as it also writes the files of the factory's own homes.
    -}
    , launcher :: Command
    -- ^ Starts a server in the folder it runs in. @--name@ and a name go after it.
    , ownFolders :: OwnFolders
    , homeFlags :: [Text]
    -- ^ For a server in a home of the factory's own.
    , tmux :: Tmux
    , seconds :: Times
    }
    deriving stock (Eq, Show)

-- | The factory's own folder, and the homes it serves in there.
data OwnFolders = OwnFolders
    { folder :: Text
    -- ^ Its name in the user's home.
    , chief :: Text
    , admin :: Text
    }
    deriving stock (Eq, Show)

-- | Agents outside every pane: each has a tmux server of its own.
data Tmux = Tmux
    { program :: AbsPath
    , prefixes :: [Text]
    -- ^ How the names of their sockets start.
    , except :: [Text]
    }
    deriving stock (Eq, Show)

data Times = Times
    { up :: Natural
    -- ^ For a server to show after its tab opened.
    , steady :: Natural
    -- ^ How long it must then live.
    , end :: Natural
    -- ^ For a program to end on each signal.
    }
    deriving stock (Eq, Show)
