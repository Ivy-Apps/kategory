{- | The gaps report (@state report gaps@): each logged gap, its status its
cluster's. A duplicate's row shows its root's status, which may lie in
another run, so the roots are resolved over every gap the store holds
("Facts.Gaps.Logic.Cluster"), not in SQL: the read-only authorizer refuses the
recursive CTE a chain of links needs. "Facts.Gaps.View.Report" reads the rows in
and prints the report as TSV or as the versioned JSON 'schemaName' states.
-}
module Facts.Gaps.Logic.Report (
    LoggedGap (..),
    ReportedGap (..),
    reported,
    ofRepo,
    Format (..),
    reportVersion,
    schemaName,
) where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Facts.Gaps.Data.Stored.Gap (GapKind, GapSource, GapStatus, Severity)
import Facts.Gaps.Logic.Cluster (
    ClusterStatus,
    clusterStatus,
    linksAmong,
    rootOf,
 )
import Shared.Show (tshow)
import Shared.Stored.Id (EventRef (..), eventRefText)
import Shared.Stored.StepArtifact (Repo, sameRepo)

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

{- | The kept gaps, in run then seq order, each with its cluster's root and
status over every gap logged. 'Left' names a gap whose root is no logged
gap: a bug.
-}
reported :: [LoggedGap] -> Either Text [ReportedGap]
reported gaps = traverse resolved (sortOn (.ref) [gap | gap <- gaps, gap.kept])
  where
    statuses = Map.fromList [(gap.ref, gap.status) | gap <- gaps]
    named = linksAmong statuses
    resolved gap = case clusterStatus named (`Map.lookup` statuses) gap.ref of
        Just status -> Right (reportedAs (rootOf named gap.ref) status gap)
        Nothing -> Left ("gap " <> eventRefText gap.ref <> " resolves to no stored gap")

reportedAs :: EventRef -> ClusterStatus -> LoggedGap -> ReportedGap
reportedAs root status gap =
    ReportedGap
        { ref = gap.ref
        , root
        , status
        , repo = gap.repo
        , source = gap.source
        , kind = gap.kind
        , severity = gap.severity
        , area = gap.area
        , reporterRole = gap.reporterRole
        , text = gap.text
        }

-- | The gaps of this repo's runs ('sameRepo'). A run with no repo is of none.
ofRepo :: Repo -> [ReportedGap] -> [ReportedGap]
ofRepo repo = filter (\gap -> any (sameRepo repo) gap.repo)

-- | How the report prints: TSV for people and @state sql@ habits, or the versioned JSON.
data Format = Tsv | Json
    deriving stock (Eq, Show)

-- | The JSON's version: a change of a field's meaning makes the next, in a new schema file.
reportVersion :: Int
reportVersion = 1

-- | The schema the JSON follows, in @programs/agents/kernel/schema/@.
schemaName :: Text
schemaName = "gaps-report.v" <> tshow reportVersion <> ".schema.json"
