-- | The gaps report's rows, and how it prints.
module Facts.Gaps.Data.Derived.Report (
    LoggedGap (..),
    ReportedGap (..),
    Format (..),
) where

import Data.Text (Text)
import Facts.Gaps.Data.Derived.Cluster (ClusterStatus)
import Facts.Gaps.Data.Derived.State (GapStatus)
import Facts.Gaps.Data.Stored.Gap (GapKind, GapSource, Severity)
import Shared.Stored.Id (EventRef)
import Shared.Stored.StepArtifact (Repo)

{- | A gap as its run logged it: its own status, its run's repo, which a run
outside a GitHub clone has none of, and whether the report's filter keeps it.
-}
data LoggedGap = LoggedGap
    { ref :: EventRef
    , status :: GapStatus
    , kept :: Bool
    , repo :: Maybe Repo
    , source :: GapSource
    , kind :: GapKind
    , severity :: Severity
    , area :: Text
    , reporterRole :: Text
    , text :: Text
    }
    deriving stock (Eq, Show)

-- | A gap as the report shows it: its cluster's root and that root's status.
data ReportedGap = ReportedGap
    { ref :: EventRef
    , root :: EventRef
    , status :: ClusterStatus
    , repo :: Maybe Repo
    , source :: GapSource
    , kind :: GapKind
    , severity :: Severity
    , area :: Text
    , reporterRole :: Text
    , text :: Text
    }
    deriving stock (Eq, Show)

-- | How the report prints: TSV for people and @state sql@ habits, or the versioned JSON.
data Format = Tsv | Json
    deriving stock (Eq, Show)
