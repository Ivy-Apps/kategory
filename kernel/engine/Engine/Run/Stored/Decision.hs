-- | A design decision a run logged: who made it, how much it weighs, and its words.
module Engine.Run.Stored.Decision (
    Decision (..),
    DecidedBy (..),
    decisionLine,
) where

import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole, roleText)
import Engine.Run.Stored.Weight (Weight (..))
import Shared.Stored.Text (Verbatim, oneLineText, plainLine, verbatimText)

data Decision = Decision
    { by :: DecidedBy
    , weight :: Weight
    , words :: Verbatim
    }
    deriving stock (Eq, Show)

-- | Who decided: the run's lead, or a worker of this role.
data DecidedBy = Lead | Worker AgentRole
    deriving stock (Eq, Show)

{- | A decision on one line, who first: @by the lead, important: Kept
SQLite@. A routine one names no weight.
-}
decisionLine :: Decision -> Text
decisionLine decision =
    oneLineText . plainLine $
        "by " <> who <> weighed <> ": " <> verbatimText decision.words
  where
    who = case decision.by of
        Lead -> "the lead"
        Worker role -> "worker " <> roleText role
    weighed = case decision.weight of
        Routine -> ""
        Important -> ", important"
