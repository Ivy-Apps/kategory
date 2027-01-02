-- | What the user asks to end, and who asks.
module Processes.Factory.Data.Derived.Request (
    Scope (..),
    inScope,
    Request (..),
    Caller (..),
) where

import Data.Set (Set)
import Data.Set qualified as Set
import Processes.Factory.Data.Derived.Served (Repository, Served (..))
import Processes.Relay.Api (PaneId)

data Scope
    = Everything
    | Only (Set Repository)
    deriving stock (Eq, Show)

-- | A folder git does not know is in no named scope.
inScope :: Scope -> Maybe Served -> Bool
inScope = \case
    Everything -> const True
    Only named -> any ((`Set.member` named) . (.repository))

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
