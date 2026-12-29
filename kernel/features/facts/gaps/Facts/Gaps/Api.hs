{- | The door of the gaps: the flaws a run met in the flow, its prose or its
tools, which gap repeats which, and where each fix stands.
-}
module Facts.Gaps.Api (
    -- * Events
    GapEvent (..),
    gapEventType,
    gapEventData,
    gapEventReaders,

    -- * Gap
    Closure (..),
    Evidence (..),
    Gap (..),
    GapArea (..),
    GapChange (..),
    GapDraft (..),
    GapKind (..),
    GapLine (..),
    GapMove (..),
    GapSource (..),
    GapStatus (..),
    GapText,
    Severity (..),
    StatusChange (..),
    Tracked (..),
    draft,
    filed,
    gapAreaText,
    gapKindText,
    gapLineRule,
    gapLineText,
    gapSourceMeaning,
    gapSourceText,
    gapTextText,
    isOpen,
    lineGap,
    linkingType,
    parseGapLine,
    parseGapText,
    severityMeaning,
    severityText,
    statusGapChange,

    -- * The run's gaps
    Refusal (..),
    Verdict (..),
    decide,
    evolve,
    gapShown,
    openGaps,

    -- * Cluster
    ClusterStatus (..),
    LinkDecision (..),
    LinkRefusal (..),
    Links,
    decideLink,
    linkedTo,
    linksAmong,
    rootOf,
    rootStatus,

    -- * Report
    Format (..),
    ReportedGap (..),
    StoredGap (..),
    ofRepo,
    printed,
    reported,
    schemaName,

    -- * Similar
    similarLines,
    OpenRoot (..),
    Scored (..),
    similar,

    -- * Commands
    GapEdit (..),
    gapInfo,
    gapSameLine,
    gapSourceUsage,
    recordGapCommand,

    -- * Refusal
    explainUnknownGap,
    explainClosedGap,
    explainLinkedGap,
    explainPendingGap,
    linkRefused,

    -- * Tables
    GapRow (..),
    evidenceInserts,
    gapInsert,
    openStatuses,
    projection,
    rows,
) where

import Facts.Gaps.Data.Derived.Cluster (
    ClusterStatus (..),
    LinkDecision (..),
    LinkRefusal (..),
 )
import Facts.Gaps.Data.Derived.Draft (GapDraft (..), GapLine (..))
import Facts.Gaps.Data.Derived.Report (Format (..), ReportedGap (..))
import Facts.Gaps.Data.Derived.State (
    GapChange (..),
    GapStatus (..),
    Refusal (..),
    StatusChange (..),
    Tracked (..),
    Verdict (..),
 )
import Facts.Gaps.Data.Stored.Codec (gapEventData, gapEventReaders)
import Facts.Gaps.Data.Stored.Event (GapEvent (..), gapEventType)
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    Evidence (..),
    Gap (..),
    GapArea (..),
    GapKind (..),
    GapMove (..),
    GapSource (..),
    GapText,
    Severity (..),
    gapAreaText,
    gapKindText,
    gapSourceMeaning,
    gapSourceText,
    gapTextText,
    linkingType,
    parseGapText,
    severityMeaning,
    severityText,
 )
import Facts.Gaps.Logic.Cluster (
    Links,
    decideLink,
    linkedTo,
    linksAmong,
    rootOf,
    rootStatus,
 )
import Facts.Gaps.Logic.Decide (decide)
import Facts.Gaps.Logic.Evolve (evolve)
import Facts.Gaps.Logic.Line (
    draft,
    filed,
    gapLineRule,
    gapLineText,
    lineGap,
    parseGapLine,
 )
import Facts.Gaps.Logic.Report (ofRepo, schemaName)
import Facts.Gaps.Logic.Similar (OpenRoot (..), Scored (..), similar)
import Facts.Gaps.Logic.Status (isOpen, statusGapChange)
import Facts.Gaps.View.Command (GapEdit (..), gapInfo)
import Facts.Gaps.View.FixLines (gapSourceUsage, recordGapCommand)
import Facts.Gaps.View.Lines (gapShown, openGaps, similarLines)
import Facts.Gaps.View.Refusal (
    explainClosedGap,
    explainLinkedGap,
    explainPendingGap,
    explainUnknownGap,
    gapSameLine,
    linkRefused,
 )
import Facts.Gaps.View.Report (StoredGap (..), printed, reported)
import Facts.Gaps.View.Table (
    GapRow (..),
    evidenceInserts,
    gapInsert,
    openStatuses,
    projection,
    rows,
 )
