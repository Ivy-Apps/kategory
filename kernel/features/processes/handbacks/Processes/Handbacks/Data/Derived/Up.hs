-- | A child run's hand-back on its way to its parent.
module Processes.Handbacks.Data.Derived.Up (
    Up (..),
) where

import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Principal (Parent (..))
import Shared.Stored.Id (RunId)

{- | A child run's hand-back to its parent: the parent, the child's run, its
role, what makes the hand-back one, and the text.
-}
data Up = Up
    { parent :: Parent
    , child :: RunId
    , role :: AgentRole
    , once :: Text
    , text :: Text
    }
