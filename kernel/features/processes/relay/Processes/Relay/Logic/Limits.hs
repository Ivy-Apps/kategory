{- | The time the old side takes. An agent's shell tool ends a command after 120
seconds, and a relay cut before the ticket is decided tells the user nothing.
-}
module Processes.Relay.Logic.Limits (childSeconds, decisionSeconds, inTime) where

import Numeric.Natural (Natural)
import Processes.Relay.Data.Derived.Backend (Limits (..))

-- | For each program the old side runs: the login check, @state@, trust.
childSeconds :: Natural
childSeconds = 15

{- | The most that can pass until the ticket is taken or withdrawn: three
programs, three answers of the terminal app, and the wait for the tab.
-}
decisionSeconds :: Limits -> Natural
decisionSeconds limits = 3 * childSeconds + 3 * limits.answer + limits.open

-- | Whether that leaves the shell tool's limit at least 20 seconds of room.
inTime :: Limits -> Bool
inTime limits = decisionSeconds limits <= 100
