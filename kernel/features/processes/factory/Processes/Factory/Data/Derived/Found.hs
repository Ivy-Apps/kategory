-- | What runs in the terminal app's panes, and beside them in tmux.
module Processes.Factory.Data.Derived.Found (
    Names (..),
    PaneId (..),
    Pane (..),
    Program (..),
    Kind (..),
    Target (..),
    Found (..),
    Seen (..),
) where

import Data.Set (Set)
import Data.Text (Text)
import Processes.Relay.Api (Pid)
import Shared.Stored.StepArtifact (NonBlank)

{- | How the agent's vendor spells its programs. The kernel names none, so the
backend hands them in.
-}
data Names = Names
    { agents :: Set Text
    -- ^ File names of the agent's program.
    , serve :: Text
    -- ^ The agent's first argument when it is a server.
    , remoteFlag :: Text
    -- ^ Given to an agent the user reaches from the phone.
    , loop :: Text
    -- ^ The program that starts a server again.
    , relay :: Text
    -- ^ The program that opens the next agent in a tab.
    }
    deriving stock (Eq, Show)

newtype PaneId = PaneId NonBlank
    deriving stock (Eq, Ord, Show)

-- | A pane and the programs in its foreground.
data Pane = Pane
    { pane :: PaneId
    , group :: Pid
    -- ^ The foreground process group.
    , programs :: [Program]
    }
    deriving stock (Eq, Show)

data Program = Program
    { pid :: Pid
    , argv :: [Text]
    , folder :: Maybe Text
    }
    deriving stock (Eq, Show)

data Kind
    = Server
    | -- | The loop alone: its server stopped, and it starts it again soon.
      Waiting
    | -- | An agent a relay opened in a tab of its own.
      Relayed
    | -- | An agent in tmux, outside every pane.
      Detached
    deriving stock (Bounded, Enum, Eq, Show)

data Target
    = -- | The server with its loop and its agents.
      Group Pid
    | -- | One agent: its tab closes once it ended.
      Single Pid
    deriving stock (Eq, Ord, Show)

-- | A program the factory may end. @place@ is where it runs.
data Found place = Found
    { kind :: Kind
    , pane :: Maybe PaneId
    , target :: Target
    , place :: place
    }
    deriving stock (Eq, Foldable, Functor, Show, Traversable)

data Seen place
    = Ours (Found place)
    | -- | An agent the user started by hand. It has no target, so nothing can end it.
      Users place
    deriving stock (Eq, Foldable, Functor, Show, Traversable)
