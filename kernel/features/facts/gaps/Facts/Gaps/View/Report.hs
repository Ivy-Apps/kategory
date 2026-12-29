{- | The gaps report's rows read in and printed. Each stored row
('StoredGap') parses to the gap its run logged; "Facts.Gaps.Logic.Report"
resolves each one's cluster. The report prints as TSV or as the versioned
JSON 'Facts.Gaps.Logic.Report.schemaName' states.
-}
module Facts.Gaps.View.Report (
    StoredGap (..),
    reported,
    printed,
) where

import Data.Aeson (FromJSON, Value, object, (.=))
import Data.Text (Text)
import Engine.Store.Tsv (Cell (..), Result (..), tsv)
import Facts.Gaps.Data.Derived.Report (
    Format (..),
    LoggedGap (..),
    ReportedGap (..),
 )
import Facts.Gaps.Data.Stored.Gap (gapKindText, gapSourceText, severityText)
import Facts.Gaps.Logic.Cluster (rootStatus)
import Facts.Gaps.Logic.Report (reportVersion)
import Facts.Gaps.Logic.Report qualified as GapReport
import Facts.Gaps.View.Table (StatusCells (..), statusCells, storedStatus)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)
import Shared.Show (jsonText)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (EventRef (..), eventRefText, parseRunId, runIdText)
import Shared.Stored.StepArtifact (parseRepo, repoText)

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

{- | The kept gaps, each with its cluster's root and status over every gap
stored ('GapReport.reported'). 'Left' names a row whose cells the
projection never writes, or whose root is no stored gap: a bug.
-}
reported :: [StoredGap] -> Either Text [ReportedGap]
reported stored = GapReport.reported =<< traverse logged stored

-- | The gap a stored row holds, or why the projection never writes that row.
logged :: StoredGap -> Either Text LoggedGap
logged row =
    maybe
        (Left ("a gaps row the projection never writes: " <> row.runId))
        Right
        ( LoggedGap
            <$> (EventRef <$> parseRunId row.runId <*> pure row.id)
            <*> storedStatus
                StatusCells
                    { status = row.status
                    , fixPrUrl = row.fixPrUrl
                    , wontFixReason = row.wontFixReason
                    , root = EventRef <$> (parseRunId =<< row.rootRunId) <*> row.rootSeq
                    }
            <*> pure row.kept
            <*> traverse parseRepo row.repo
            <*> parseByName gapSourceText row.source
            <*> parseByName gapKindText row.kind
            <*> parseByName severityText row.severity
            <*> pure row.area
            <*> pure row.reporterRole
            <*> pure row.text
        )

printed :: Format -> [ReportedGap] -> Text
printed = \case
    Tsv -> tsv . table
    Json -> (<> "\n") . jsonText . json

{- | The rows as 'Facts.Gaps.Logic.Report.schemaName' states them: each gap's
status its cluster's, its root itself for a root.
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
