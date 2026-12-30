{- | The time the old side takes. An agent's shell tool ends a command after 120
seconds, and a relay cut before the ticket is decided tells the user nothing.
-}
module Processes.Relay.Logic.Limits (inTime, childSeconds) where

import Numeric.Natural (Natural)
import Processes.Relay.Data.Derived.Backend (Limits (..))

{- | Whether the shell tool's limit keeps at least 20 seconds of room, at the most
that can pass until the ticket is taken or withdrawn: three programs, three
answers of the terminal app, and the wait for the tab.
-}
inTime :: Limits -> Bool
inTime limits = 3 * childSeconds + 3 * limits.answer + limits.open <= 100

-- | For each program the old side runs: the login check, @state@, trust.
childSeconds :: Natural
childSeconds = 15
