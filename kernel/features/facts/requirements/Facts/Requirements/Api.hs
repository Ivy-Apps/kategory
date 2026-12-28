-- | The door of the requirements: their events, and how the log holds them.
module Facts.Requirements.Api (
    RequirementEvent (..),
    requirementEventType,
    requirementEventData,
    requirementEventReaders,
) where

import Facts.Requirements.Data.Stored.Codec (
    requirementEventData,
    requirementEventReaders,
 )
import Facts.Requirements.Data.Stored.Event (
    RequirementEvent (..),
    requirementEventType,
 )
