{- | The times the relay waits. An agent's shell tool ends a command after 120
seconds, and a relay cut before the ticket is decided tells the user nothing.
-}
module Processes.Relay.Data.Derived.Limits (
    -- No constructor: 'limitsOf' checks what it builds.
    Limits,
    Seconds (..),
    limitsOf,
    secondsOf,
    childSeconds,
) where

import Control.Monad (guard)
import Numeric.Natural (Natural)

-- | Times that 'limitsOf' checked.
newtype Limits = Limits Seconds
    deriving stock (Eq, Show)

-- | Whole seconds.
data Seconds = Seconds
    { open :: Natural
    -- ^ For the new tab to take the handover.
    , answer :: Natural
    -- ^ For one answer of the terminal app.
    , idle :: Natural
    -- ^ For the old agent to end its turn.
    , end :: Natural
    -- ^ For the old agent to end after a signal.
    , poll :: Natural
    -- ^ One round of the wait for the next agent to take the run.
    }
    deriving stock (Eq, Show)

secondsOf :: Limits -> Seconds
secondsOf (Limits seconds) = seconds

{- | Given open, answer, idle, end and poll, in that order. Nothing when one is 0,
or when the shell tool's limit would keep less than 20 seconds of room, at the
most that can pass until the ticket is taken or withdrawn: three programs, three
answers of the terminal app, and the wait for the tab.
-}
limitsOf :: Natural -> Natural -> Natural -> Natural -> Natural -> Maybe Limits
limitsOf open answer idle end poll = do
    guard (0 `notElem` [open, answer, idle, end, poll])
    guard (3 * childSeconds + 3 * answer + open <= 100)
    pure (Limits Seconds {open, answer, idle, end, poll})

-- | For each program the old side runs: the login check, @state@, trust.
childSeconds :: Natural
childSeconds = 15
