{- | The door of the gaps: their events, how the log holds them, a gap as
logged and as the reports show it, whether its cluster is still open, and a
@Gap:@ line.
-}
module Facts.Gaps.Api (
    GapEvent (..),
    gapEventType,
    gapEventData,
    gapEventReaders,
    Gap (..),
    ReportedGap (..),
    ClusterStatus (..),
    Closure (..),
    GapLine (..),
    gapLineText,
    rootStatus,
    isOpen,
    severityText,
) where

import Facts.Gaps.Data.Stored.Codec (gapEventData, gapEventReaders)
import Facts.Gaps.Data.Stored.Event (GapEvent (..), gapEventType)
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    Gap (..),
    GapLine (..),
    gapLineText,
    isOpen,
    severityText,
 )
import Facts.Gaps.Logic.Cluster (ClusterStatus (..), rootStatus)
import Facts.Gaps.Logic.Report (ReportedGap (..))
