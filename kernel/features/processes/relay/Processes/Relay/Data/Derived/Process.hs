-- | A process of this machine, told apart from a later one with its id.
module Processes.Relay.Data.Derived.Process (
    Pid,
    pidOf,
    parsePid,
    pidNumber,
    StartTime (..),
    Process (..),
    Standing (..),
    Facts (..),
    Observed (..),
) where

import Data.Bits (toIntegralSized)
import Data.Int (Int32)
import Data.Text (Text)
import Numeric.Natural (Natural)
import Shared.Stored.Words (parsePositive, positive)

{- | One process: above 0, and within POSIX's signed @pid_t@. @kill@ reads 0 or
less as a whole group, or every process.
-}
newtype Pid = Pid Int32
    deriving stock (Eq, Ord, Show)

pidOf :: Natural -> Maybe Pid
pidOf n = Pid <$> (toIntegralSized =<< positive n)

parsePid :: Text -> Maybe Pid
parsePid raw = pidOf =<< parsePositive raw

pidNumber :: Pid -> Int32
pidNumber (Pid number) = number

-- | As the system spells it. Only ever compared, on the machine that gave it.
newtype StartTime = StartTime Text
    deriving stock (Eq, Show)

-- | The start time is part of who it is: a system gives a free id out again.
data Process = Process {pid :: Pid, start :: StartTime}
    deriving stock (Eq, Show)

data Standing
    = Living
    | -- | It has ended, and waits for its parent to read its exit code.
      Zombie
    deriving stock (Eq, Show)

-- | What the system says of a process id now.
data Facts = Facts
    { parent :: Maybe Pid
    -- ^ None for the first process, and for one whose parent is out of sight.
    , start :: StartTime
    , standing :: Standing
    }
    deriving stock (Eq, Show)

-- | One look at a process id.
data Observed
    = NoProcess
    | -- | It may run, or not.
      Unreadable
    | Observed Facts
    deriving stock (Eq, Show)
