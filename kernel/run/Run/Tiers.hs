{- | Which tiers a line may take. The retier command, the replay of its event
and the list before a handover all ask here, so none offers a move another
refuses. 'Run.State.movableAt' says what a line of a run is.
-}
module Run.Tiers (
    Movable (..),
    Bound (..),
    tiersFor,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Shared.Stored.Tier (Tier (..))

-- | What a live line of a run is to a retier.
data Movable
    = -- | A note, a file or a link, or a past goal of a fleet run: it takes any tier.
      Free
    | Bound Bound
    deriving stock (Eq, Ord, Show)

-- | A line kept from a tier.
data Bound
    = -- | An instruction in force that is no goal, or a past goal of any run but a fleet's.
      Rule
    | -- | A fleet run's newest goal in force that is not archived.
      CurrentFleetGoal
    | -- | The current goal of any run but a fleet's.
      CurrentGoal
    deriving stock (Eq, Ord, Show, Enum, Bounded)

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
