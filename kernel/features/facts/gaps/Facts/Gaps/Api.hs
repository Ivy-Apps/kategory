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
    GapKind (Kernel, Other),
    GapLine (Malformed),
    GapMove (..),
    GapSource (..),
    GapStatus (..),
    GapText,
    Severity (..),
    StatusChange (..),
    Tracked (..),
    Transition (..),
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
    transition,

    -- * Cluster
    LinkDecision (..),
    LinkRefusal (..),
    Links,
    decideLink,
    linkedTo,
    linksAmong,
    rootOf,

    -- * Report
    Format (..),
    ReportedGap,
    ofRepo,
    schemaName,

    -- * Similar
    OpenRoot (..),
    Scored (..),
    similar,
) where

import Facts.Gaps.Data.Stored.Codec (gapEventData, gapEventReaders)
import Facts.Gaps.Data.Stored.Event (GapEvent (..), gapEventType)
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    Evidence (..),
    Gap (..),
    GapArea (..),
    GapChange (..),
    GapDraft (..),
    GapKind (Kernel, Other),
    GapLine (Malformed),
    GapMove (..),
    GapSource (..),
    GapStatus (..),
    GapText,
    Severity (..),
    StatusChange (..),
    Tracked (..),
    Transition (..),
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
    transition,
 )
import Facts.Gaps.Logic.Cluster (
    LinkDecision (..),
    LinkRefusal (..),
    Links,
    decideLink,
    linkedTo,
    linksAmong,
    rootOf,
 )
import Facts.Gaps.Logic.Report (Format (..), ReportedGap, ofRepo, schemaName)
import Facts.Gaps.Logic.Similar (OpenRoot (..), Scored (..), similar)
