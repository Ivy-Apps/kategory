-- | A state of a flow's graph, by name.
module Engine.Graph.Stored.StateName (
    StateName (..),
    stateNameText,
) where

import Data.Text (Text)

-- | A state of a flow's graph, by name: what people read, and an override's target.
newtype StateName = StateName Text
    deriving stock (Eq, Ord, Show)

stateNameText :: StateName -> Text
stateNameText (StateName name) = name
