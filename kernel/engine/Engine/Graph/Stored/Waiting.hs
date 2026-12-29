-- | What a run waits on outside itself.
module Engine.Graph.Stored.Waiting (
    Waiting (..),
) where

-- | What a run with no wakes of its own hands up for a run above to wait on.
data Waiting = Ci | Merge
    deriving stock (Eq, Show, Enum, Bounded)
