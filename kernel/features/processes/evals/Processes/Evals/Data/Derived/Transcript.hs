-- | What one test agent did in its turn, in no client's words.
module Processes.Evals.Data.Derived.Transcript (
    Transcript (..),
    turn,
    Session (..),
    Step (..),
    Command (..),
) where

import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole)
import Engine.Run.Stored.Span (ModelId)
import Processes.Evals.Data.Derived.Run (ClientVersion, Tokens)

-- | One turn: the steps in the order taken, then the text it ended on.
data Transcript = Transcript
    { steps :: [Step]
    , final :: Maybe Text
    -- ^ None for a turn that was cut off, or that ended on a tool call.
    , session :: Maybe Session
    -- ^ None when the client never said what it ran.
    , tokens :: Tokens
    }
    deriving stock (Eq, Show)

-- | A turn of these steps, then this final text. It names no session and no tokens.
turn :: [Step] -> Maybe Text -> Transcript
turn steps final = Transcript {steps, final, session = Nothing, tokens = mempty}

-- | What the agent ran on.
data Session = Session {model :: ModelId, client :: ClientVersion}
    deriving stock (Eq, Show)

data Step
    = Ran Command
    | -- | A shell call that names @state@ and that the shell reader cannot read.
      UnreadState
    | Spawned AgentRole
    | -- | An edit tool wrote a file under the agent's working directory.
      Edited
    | -- | It wrote to another agent.
      Messaged
    deriving stock (Eq, Show)

-- | One simple command: its words, quotes read and redirections dropped.
data Command = Command
    { words :: [Text]
    , wroteFile :: Bool
    -- ^ A redirection of it wrote a file under the agent's working directory.
    }
    deriving stock (Eq, Show)
