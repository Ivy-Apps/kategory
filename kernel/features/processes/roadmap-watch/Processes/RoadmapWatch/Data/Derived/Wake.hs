-- | A roadmap item that wakes chief.
module Processes.RoadmapWatch.Data.Derived.Wake (Wake (..), WakeReason (..)) where

import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Facts.Roadmap.Api (ItemId)

data Wake = Wake {item :: ItemId, reason :: WakeReason}
    deriving stock (Eq, Show)

-- | The standings that need chief, each with the items that make it another wake.
data WakeReason
    = DeployToAsk
    | DeployOverdue
    | ClosedWithoutMerge
    | StartsSpent
    | -- | Its branch lacks the final head of these, and no engineer is there to bring it in.
      HeadsLacked (NonEmpty ItemId)
    | ToMergeFirst
    | DraftPrMissing
    | -- | Its engineer ended before the work did: the next one builds on these items.
      EngineerGone (Set ItemId)
    | -- | Its first start can come, on these items.
      ReadyToStart (Set ItemId)
    deriving stock (Eq, Show)
