-- | Where a run's lead stands in the chain a question climbs.
module Engine.Run.Rung (
    Rung (..),
) where

{- | A rung of the chain a question climbs; the user is the top. The
review-lead's rung is its own: a review never asks the user (P17), so its
lead keeps every question an engineer's lead would forward.
-}
data Rung = Worker | Lead | ReviewLead | Orchestrator | User
    deriving stock (Eq, Show, Enum, Bounded)
