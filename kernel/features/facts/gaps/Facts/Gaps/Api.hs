{- | What a caller outside the gaps feature reads of it: a gap as logged and
as the reports show it, whether its cluster is still open, and a @Gap:@ line.
-}
module Facts.Gaps.Api (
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
