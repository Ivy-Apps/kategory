-- | A subagent's role, as a flow names it and the log keeps it.
module Engine.Graph.Stored.AgentRole (AgentRole (..), roleText) where

import Data.Text (Text)

-- | A subagent's role, as @state handback <role>@ names it: @implementer@.
newtype AgentRole = AgentRole Text
    deriving stock (Eq, Ord, Show)

roleText :: AgentRole -> Text
roleText (AgentRole name) = name
