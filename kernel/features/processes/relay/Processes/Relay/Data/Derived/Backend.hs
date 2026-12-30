{- | What the relay is told of the agent it starts. The kernel names no agent's
vendor, so the backend hands all of this in as one data file.
-}
module Processes.Relay.Data.Derived.Backend (
    Backend (..),
    Command (..),
    commandWords,
    FlagValue (..),
    When (..),
    Limits (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Numeric.Natural (Natural)
import Processes.Relay.Data.Derived.Environment (Name)
import Shared.Stored.Artifact (AbsPath, pathText)
import Shared.Stored.StepArtifact (NonBlank)

data Backend = Backend
    { command :: Command
    -- ^ Starts an agent. Flags and the prompt go after it.
    , login :: NonEmpty Text
    -- ^ Goes after 'command': exit 0 when the agent is logged in.
    , pidVariable :: Name
    -- ^ Holds the old agent's process id.
    , drops :: Set Name
    -- ^ What the old agent's session set, and the next must not inherit.
    , flags :: Map NonBlank FlagValue
    , trust :: AbsPath
    -- ^ Run with a folder and what to do next: exit 0 when an agent may start there.
    , limits :: Limits
    }
    deriving stock (Eq, Show)

data Command = Command {program :: AbsPath, arguments :: [Text]}
    deriving stock (Eq, Show)

-- | The program, then its arguments: an argv, as JSON holds it.
commandWords :: Command -> [Text]
commandWords command = pathText command.program : command.arguments

-- | Where a flag's value comes from, and so when the flag is added.
data FlagValue
    = -- | The first of these that is set and not empty. None is: no flag.
      FromVariable (NonEmpty Name)
    | FromSessionName When
    deriving stock (Eq, Show)

data When
    = Always
    | -- | One of these is set and not empty.
      AnyOf (NonEmpty Name)
    deriving stock (Eq, Show)

-- | How long the relay waits, in whole seconds, each above 0.
data Limits = Limits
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
