{- | The gaps report's rows: each gap the store holds, its status its
cluster's. A duplicate's row shows its root's status, which may lie in
another run, so the roots are resolved here over every gap the store holds
("State.Run.GapCluster"), not in SQL: the read-only authorizer refuses the
recursive CTE a chain of links needs. The rows print as TSV or as the
versioned JSON 'schemaName' states.
-}
module Data.Report.Gaps (
    StoredGap (..),
    ReportedGap (..),
    reported,
    ofRepo,
    Format (..),
    printed,
    schemaName,
) where

import Data.Aeson (FromJSON, Value, object, (.=))
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Projection.Gaps (StatusCells (..), statusCells, storedStatus)
import Data.Text (Text)
import Data.Tsv (Cell (..), Result (..), tsv)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)
import State.Category.Fuel (parseByName)
import State.Run.Gap (
    GapKind,
    GapSource,
    GapStatus,
    Severity,
    gapKindText,
    gapSourceText,
    severityText,
 )
import State.Run.GapCluster (
    ClusterStatus,
    clusterStatus,
    linksAmong,
    rootOf,
    rootStatus,
 )
import State.Run.Id (EventRef (..), eventRefText, parseRunId, runIdText)
import State.Show (jsonText, tshow)
import State.Step.Artifact (Repo, parseRepo, repoText, sameRepo)

{- | A gap's row as the store holds it, its cells as @gaps@ spells them, and
its run's repo as @run_states@ spells it; @kept@ when the report's filter keeps
it. Read back as a JSON object.
-}
data StoredGap = StoredGap
    { runId :: Text
    , id :: Natural
    , kept :: Bool
    , repo :: Maybe Text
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

{- | A gap as the report shows it: its cluster's root and that root's
status, and its run's repo, which a run outside a GitHub clone has none of.
-}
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

-- | A stored gap read: its ref, its own status, its run's repo and its typed cells.
data Parsed = Parsed
    { ref :: EventRef
    , status :: GapStatus
    , repo :: Maybe Repo
    , source :: GapSource
    , kind :: GapKind
    , severity :: Severity
    , row :: StoredGap
    }

{- | The kept gaps, in run then seq order, each with its cluster's root and
status over every gap stored. 'Left' names a row whose cells the
projection never writes, or whose root is no stored gap: a bug.
-}
reported :: [StoredGap] -> Either Text [ReportedGap]
reported stored = do
    gaps <- traverse parsed stored
    let statuses = Map.fromList [(gap.ref, gap.status) | gap <- gaps]
        named = linksAmong statuses
        resolved gap = case clusterStatus named (`Map.lookup` statuses) gap.ref of
            Just status -> Right (reportedAs (rootOf named gap.ref) status gap)
            Nothing -> Left ("gap " <> eventRefText gap.ref <> " resolves to no stored gap")
    traverse resolved (sortOn (.ref) [gap | gap <- gaps, gap.row.kept])
  where
    parsed :: StoredGap -> Either Text Parsed
    parsed row =
        maybe
            (Left ("a gaps row the projection never writes: " <> row.runId))
            Right
            ( Parsed
                <$> (EventRef <$> parseRunId row.runId <*> pure row.id)
                <*> storedStatus
                    StatusCells
                        { status = row.status
                        , fixPrUrl = row.fixPrUrl
                        , wontFixReason = row.wontFixReason
                        , root = EventRef <$> (parseRunId =<< row.rootRunId) <*> row.rootSeq
                        }
                <*> traverse parseRepo row.repo
                <*> parseByName gapSourceText row.source
                <*> parseByName gapKindText row.kind
                <*> parseByName severityText row.severity
                <*> pure row
            )

reportedAs :: EventRef -> ClusterStatus -> Parsed -> ReportedGap
reportedAs root status gap =
    ReportedGap
        { ref = gap.ref
        , root
        , status
        , repo = gap.repo
        , source = gap.source
        , kind = gap.kind
        , severity = gap.severity
        , area = gap.row.area
        , reporterRole = gap.row.reporterRole
        , text = gap.row.text
        }

-- | The gaps of this repo's runs ('sameRepo'). A run with no repo is of none.
ofRepo :: Repo -> [ReportedGap] -> [ReportedGap]
ofRepo repo = filter (\gap -> any (sameRepo repo) gap.repo)

-- | How the report prints: TSV for people and @state sql@ habits, or the versioned JSON.
data Format = Tsv | Json
    deriving stock (Eq, Show)

printed :: Format -> [ReportedGap] -> Text
printed = \case
    Tsv -> tsv . table
    Json -> (<> "\n") . jsonText . json

-- | The JSON's version: a change of a field's meaning makes the next, in a new schema file.
reportVersion :: Int
reportVersion = 1

-- | The schema the JSON follows, in @programs/agents/kernel/schema/@.
schemaName :: Text
schemaName = "gaps-report.v" <> tshow reportVersion <> ".schema.json"

{- | The rows as 'schemaName' states them: each gap's status its cluster's,
its root itself for a root.
-}
json :: [ReportedGap] -> Value
json gaps = object ["version" .= reportVersion, "gaps" .= map gapJson gaps]
  where
    gapJson gap =
        object
            [ "ref" .= eventRefText gap.ref
            , "run" .= runIdText gap.ref.run
            , "repo" .= fmap repoText gap.repo
            , "kind" .= gapKindText gap.kind
            , "source" .= gapSourceText gap.source
            , "severity" .= severityText gap.severity
            , "status" .= (statusCells (rootStatus gap.status)).status
            , "root" .= eventRefText gap.root
            , "text" .= gap.text
            ]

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
            , Text (gapSourceText gap.source)
            , Text (gapKindText gap.kind)
            , Text (severityText gap.severity)
            , Text gap.area
            , Text cells.status
            , maybe Null Text cells.fixPrUrl
            , maybe Null Text cells.wontFixReason
            , Text gap.reporterRole
            , Text gap.text
            ]
