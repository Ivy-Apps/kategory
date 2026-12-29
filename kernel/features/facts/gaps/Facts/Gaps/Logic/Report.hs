{- | The gaps report (@state report gaps@): each logged gap, its status its
cluster's. A duplicate's row shows its root's status, which may lie in
another run, so the roots are resolved over every gap the store holds
("Facts.Gaps.Logic.Cluster"), not in SQL: the read-only authorizer refuses the
recursive CTE a chain of links needs. "Facts.Gaps.View.Report" reads the rows in
and prints the report as TSV or as the versioned JSON 'schemaName' states.
-}
module Facts.Gaps.Logic.Report (
    reported,
    ofRepo,
    reportVersion,
    schemaName,
) where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Facts.Gaps.Data.Derived.Cluster (ClusterStatus)
import Facts.Gaps.Data.Derived.Report (LoggedGap (..), ReportedGap (..))
import Facts.Gaps.Logic.Cluster (
    clusterStatus,
    linksAmong,
    rootOf,
 )
import Shared.Stored.Id (EventRef (..), eventRefText)
import Shared.Stored.StepArtifact (Repo, sameRepo)
import Shared.Stored.Words (tshow)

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

-- | The JSON's version: a change of a field's meaning makes the next, in a new schema file.
reportVersion :: Int
reportVersion = 1

-- | The schema the JSON follows, in @kernel/schema/@.
schemaName :: Text
schemaName = "gaps-report.v" <> tshow reportVersion <> ".schema.json"
