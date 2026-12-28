-- | A roadmap item that wakes chief.
module Processes.RoadmapWatch.Data.Derived.Wake (Wake (..)) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Facts.Roadmap.Api (ItemId, Standing)

data Wake = Wake
    { item :: ItemId
    , standing :: Standing
    , key :: NonEmpty Text
    -- ^ What makes it the same wake, its kind first.
    }
    deriving stock (Eq, Show)
