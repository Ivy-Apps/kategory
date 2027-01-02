-- | What the user asks to end, and who asks.
module Processes.Factory.Data.Derived.Request (
    Scope (..),
    Request (..),
    Caller (..),
) where

import Data.Set (Set)
import Processes.Factory.Data.Derived.Found (PaneId)
import Processes.Factory.Data.Derived.Served (Repository)

data Scope
    = Everything
    | Only (Set Repository)
    deriving stock (Eq, Show)

data Request
    = Stop Scope
    | -- | Only servers: an agent that left its server's tab cannot be opened again.
      Restart Scope
    deriving stock (Eq, Show)

-- | Nothing of the caller is ended, or a command could cut off who gave it.
data Caller = Caller
    { pane :: PaneId
    , repositories :: Set Repository
    -- ^ The one it runs in, and the one its pane serves.
    }
    deriving stock (Eq, Show)
