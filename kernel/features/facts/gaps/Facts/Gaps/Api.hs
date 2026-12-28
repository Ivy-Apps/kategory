{- | What a caller outside the gaps feature reads of it: a gap as the reports
show it, and whether its cluster is still open.
-}
module Facts.Gaps.Api (
    ReportedGap (..),
    ClusterStatus (..),
    Closure (..),
    rootStatus,
    isOpen,
    severityText,
) where

import Facts.Gaps.Data.Stored.Gap (Closure (..), isOpen, severityText)
import Facts.Gaps.Logic.Cluster (ClusterStatus (..), rootStatus)
import Facts.Gaps.Logic.Report (ReportedGap (..))
