-- | A question as it reached a run, and who put it.
module Facts.Questions.Data.Stored.Asking (
    Asking (..),
    Asker (..),
) where

import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Facts.Questions.Data.Stored.Question (Question)
import Shared.Stored.Id (RunId)

-- | A question as it reached this run, and the step the run was at.
data Asking = Asking {question :: Question, step :: StateName, from :: Asker}
    deriving stock (Eq, Show)

-- | Who put the question to this run.
data Asker = Itself | Subagent AgentRole | ChildRun RunId
    deriving stock (Eq, Show)
