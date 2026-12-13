{- | The gaps report's rows: each gap the store holds, its status its
cluster's. A duplicate's row shows its root's status, which may lie in
another run, so the roots are resolved here over every gap the store holds
("State.Run.GapCluster"), not in SQL: the read-only authorizer refuses the
recursive CTE a chain of links needs.
-}
module Data.Report.Gaps (
    StoredGap (..),
    ReportedGap (..),
    reported,
    table,
) where

import Data.Aeson (FromJSON)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Projection.Gaps (StatusCells (..), statusCells, storedStatus)
import Data.Text (Text)
import Data.Tsv (Cell (..), Result (..))
import GHC.Generics (Generic)
import Numeric.Natural (Natural)
import State.Run.Gap (GapStatus)
import State.Run.GapCluster (
    ClusterStatus,
    clusterStatus,
    linksAmong,
    rootOf,
    rootStatus,
 )
import State.Run.Id (EventRef (..), eventRefText, parseRunId)

{- | A gap's row as the store holds it, its cells as @gaps@ spells them;
@kept@ when the report's filter keeps it. Read back as a JSON object.
-}
data StoredGap = StoredGap
    { runId :: Text
    , id :: Natural
    , kept :: Bool
    , source :: Text
    , kind :: Text
    , severity :: Text
    , area :: Text
    , status :: Text
    , fixPrUrl :: Maybe Text
    , wontFixReason :: Maybe Text
    , rootRunId :: Maybe Text
    , rootSeq :: Maybe Natural
    , reporterRole :: Text
    , text :: Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON)

-- | A gap as the report shows it: its cluster's root and that root's status.
data ReportedGap = ReportedGap
    { ref :: EventRef
    , root :: EventRef
    , status :: ClusterStatus
    , source :: Text
    , kind :: Text
    , severity :: Text
    , area :: Text
    , reporterRole :: Text
    , text :: Text
    }
    deriving stock (Eq, Show)

{- | The kept gaps, in run then seq order, each with its cluster's root and
status over every gap stored. 'Left' names a row whose cells the
projection never writes, or whose root is no stored gap: a bug.
-}
reported :: [StoredGap] -> Either Text [ReportedGap]
reported stored = do
    gaps <- traverse parsed stored
    let statuses = Map.fromList [(ref, status) | (ref, status, _) <- gaps]
        named = linksAmong statuses
        resolved (ref, _, row) = case clusterStatus named (`Map.lookup` statuses) ref of
            Just status -> Right (reportedAs ref (rootOf named ref) status row)
            Nothing -> Left ("gap " <> eventRefText ref <> " resolves to no stored gap")
    traverse
        resolved
        (sortOn (\(ref, _, _) -> ref) [gap | gap@(_, _, row) <- gaps, row.kept])
  where
    parsed :: StoredGap -> Either Text (EventRef, GapStatus, StoredGap)
    parsed row =
        maybe
            (Left ("a gaps row the projection never writes: " <> row.runId))
            Right
            ( (,,)
                <$> (EventRef <$> parseRunId row.runId <*> pure row.id)
                <*> storedStatus
                    StatusCells
                        { status = row.status
                        , fixPrUrl = row.fixPrUrl
                        , wontFixReason = row.wontFixReason
                        , root = EventRef <$> (parseRunId =<< row.rootRunId) <*> row.rootSeq
                        }
                <*> pure row
            )

reportedAs :: EventRef -> EventRef -> ClusterStatus -> StoredGap -> ReportedGap
reportedAs ref root status row =
    ReportedGap
        { ref
        , root
        , status
        , source = row.source
        , kind = row.kind
        , severity = row.severity
        , area = row.area
        , reporterRole = row.reporterRole
        , text = row.text
        }

{- | The rows as @report gaps@ prints them: each gap as @<run>:<seq>@, and
its cluster's status, fix and reason in the columns @gaps@ names them by.
-}
table :: [ReportedGap] -> Result
table =
    Result
        [ "gap"
        , "source"
        , "kind"
        , "severity"
        , "area"
        , "status"
        , "fix_pr_url"
        , "wont_fix_reason"
        , "reporter_role"
        , "text"
        ]
        . map row
  where
    row gap =
        let cells = statusCells (rootStatus gap.status)
         in [ Text (eventRefText gap.ref)
            , Text gap.source
            , Text gap.kind
            , Text gap.severity
            , Text gap.area
            , Text cells.status
            , maybe Null Text cells.fixPrUrl
            , maybe Null Text cells.wontFixReason
            , Text gap.reporterRole
            , Text gap.text
            ]
