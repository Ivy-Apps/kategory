-- | A terminal app that can open a tab, seen from an agent in one of its panes.
module Processes.Relay.Data.Derived.Host (
    Variables (..),
    Place (..),
    PaneId (..),
    WorkspaceId (..),
    Tab (..),
) where

import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Processes.Relay.Data.Derived.Backend (Command)
import Processes.Relay.Data.Derived.Environment (Name)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.StepArtifact (NonBlank)

-- | The names a host sets in its panes.
data Variables = Variables {socket :: Name, pane :: Name}
    deriving stock (Eq, Show)

-- | Where those variables point. They may be leaked, or older than the host.
data Place = Place
    { socket :: ByteString
    -- ^ The path of the host's socket, as bytes: a folder may be no UTF-8.
    , pane :: PaneId
    }
    deriving stock (Eq, Show)

newtype PaneId = PaneId NonBlank
    deriving stock (Eq, Show)

newtype WorkspaceId = WorkspaceId NonBlank
    deriving stock (Eq, Show)

-- | The tab to open. No Show: its environment holds the user's tokens.
data Tab = Tab
    { workspace :: WorkspaceId
    , label :: Text
    , folder :: AbsPath
    , command :: Command
    , environment :: Map Name Text
    }
