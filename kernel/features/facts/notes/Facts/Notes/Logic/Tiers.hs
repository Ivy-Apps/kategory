{- | Which tiers a line may take. The retier command, the replay of its event
and the list before a handover all ask here, so none offers a move another
refuses.
-}
module Facts.Notes.Logic.Tiers (tiersFor) where

import Data.List.NonEmpty (NonEmpty (..))
import Facts.Notes.Data.Derived.State (Bound (..), Movable (..))
import Shared.Stored.Tier (Tier (..))

{- | The tiers it may take, most important first. Every line may be core. The
current goal is never useful, as a fresh agent reads it whole; only a fleet
run outlives its goals, so only it archives one.
-}
tiersFor :: Movable -> NonEmpty Tier
tiersFor = \case
    Free -> Core :| [Useful, Archive]
    Bound Rule -> Core :| [Useful]
    Bound CurrentFleetGoal -> Core :| [Archive]
    Bound CurrentGoal -> Core :| []
