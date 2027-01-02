-- | What runs in the terminal app's panes, and beside them in tmux.
module Processes.Factory.Data.Derived.Found (
    Names (..),
    Pane (..),
    Program (..),
    Kind (..),
    isServer,
    isServing,
    paneOf,
    Target (..),
    targetOf,
    Found (..),
    Seen (..),
) where

import Data.Set (Set)
import Data.Text (Text)
import Processes.Relay.Api (PaneId, Pid)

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

-- | Each with its pane, if it has one, and what to signal to end it.
data Kind
    = -- | With its process group.
      Server PaneId Pid
    | {- | The loop alone: its server stopped, and it starts it again soon. With
      its process group.
      -}
      Waiting PaneId Pid
    | -- | An agent a relay opened in a tab of its own. With the agent's process.
      Relayed PaneId Pid
    | -- | An agent in tmux, outside every pane. With the agent's process.
      Detached Pid
    deriving stock (Eq, Show)

isServer :: Kind -> Bool
isServer = \case
    Server _ _ -> True
    Waiting _ _ -> False
    Relayed _ _ -> False
    Detached _ -> False

-- | Its folder needs no other server.
isServing :: Kind -> Bool
isServing = \case
    Server _ _ -> True
    Waiting _ _ -> True
    Relayed _ _ -> False
    Detached _ -> False

paneOf :: Kind -> Maybe PaneId
paneOf = \case
    Server pane _ -> Just pane
    Waiting pane _ -> Just pane
    Relayed pane _ -> Just pane
    Detached _ -> Nothing

data Target
    = -- | The server with its loop and its agents.
      Group Pid
    | -- | One agent: its tab closes once it ended.
      Single Pid
    deriving stock (Eq, Ord, Show)

targetOf :: Kind -> Target
targetOf = \case
    Server _ group -> Group group
    Waiting _ group -> Group group
    Relayed _ pid -> Single pid
    Detached pid -> Single pid

-- | A program the factory may end. @place@ is where it runs.
data Found place = Found
    { kind :: Kind
    , place :: place
    }
    deriving stock (Eq, Foldable, Functor, Show, Traversable)

data Seen place
    = Ours (Found place)
    | -- | An agent the user started by hand. It has no target, so nothing can end it.
      Users place
    deriving stock (Eq, Foldable, Functor, Show, Traversable)
