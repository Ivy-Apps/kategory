{- | The door of the requirements: what a run must meet, each under an id that is
never used again, and how each was checked.
-}
module Facts.Requirements.Api (
    -- * Events
    RequirementEvent (..),
    requirementEventType,
    requirementEventData,
    requirementEventReaders,

    -- * Requirement
    GroupingRefusal (..),
    Judged (rows, verdicts),
    Refusal (..),
    Requirement (Requirement),
    Requirements,
    added,
    balancedCeiling,
    cappedPartition,
    changed,
    dropped,
    empty,
    groupSize,
    judgedAgainst,
    live,
    lowCeiling,
    markdown,
    nextId,
    partition,
    requirementGroups,
    sourceText,
    statusLine,
    totality,
    verdictKey,
) where

import Facts.Requirements.Data.Stored.Codec (
    requirementEventData,
    requirementEventReaders,
 )
import Facts.Requirements.Data.Stored.Event (
    RequirementEvent (..),
    requirementEventType,
 )
import Facts.Requirements.Data.Stored.Requirement (
    GroupingRefusal (..),
    Judged (rows, verdicts),
    Refusal (..),
    Requirement (Requirement),
    Requirements,
    added,
    balancedCeiling,
    cappedPartition,
    changed,
    dropped,
    empty,
    groupSize,
    judgedAgainst,
    live,
    lowCeiling,
    markdown,
    nextId,
    partition,
    requirementGroups,
    sourceText,
    statusLine,
    totality,
    verdictKey,
 )
