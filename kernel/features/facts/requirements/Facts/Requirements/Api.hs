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
    liveTexts,
    lowCeiling,
    markdown,
    nextId,
    partition,
    requirementGroups,
    sourceText,
    statusLine,
    totality,
    verdictKey,

    -- * Commands
    RequirementEdit (..),
    requirementGroup,
    requirementInfo,
    requirementVerdict,
    requirementsInfo,

    -- * Refusals
    explainGrouping,
    explainRequirement,
    explainUnjudged,
    requirementAddFix,
) where

import Facts.Requirements.Data.Derived.Judged (Judged (rows, verdicts))
import Facts.Requirements.Data.Derived.State (
    Refusal (..),
    Requirements,
    empty,
    live,
    liveTexts,
    nextId,
 )
import Facts.Requirements.Data.Stored.Codec (
    requirementEventData,
    requirementEventReaders,
 )
import Facts.Requirements.Data.Stored.Event (
    RequirementEvent (..),
    requirementEventType,
 )
import Facts.Requirements.Data.Stored.Requirement (
    Requirement (Requirement),
    sourceText,
 )
import Facts.Requirements.Logic.Decide (added, changed, dropped)
import Facts.Requirements.Logic.Grouping (
    GroupingRefusal (..),
    balancedCeiling,
    cappedPartition,
    groupSize,
    lowCeiling,
    partition,
    requirementGroups,
 )
import Facts.Requirements.Logic.Judge (judgedAgainst, totality, verdictKey)
import Facts.Requirements.View.Command (
    RequirementEdit (..),
    requirementGroup,
    requirementInfo,
    requirementVerdict,
    requirementsInfo,
 )
import Facts.Requirements.View.Lines (markdown, statusLine)
import Facts.Requirements.View.Refusal (
    explainGrouping,
    explainRequirement,
    explainUnjudged,
    requirementAddFix,
 )
