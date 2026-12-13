{- | The gaps report's rows read in and printed. Each stored row
("Data.Report") parses to the gap its run logged; "State.Run.GapReport"
resolves each one's cluster. The report prints as TSV or as the versioned
JSON 'State.Run.GapReport.schemaName' states.
-}
module Data.Report.Gaps (
    reported,
    printed,
) where

import Data.Aeson (Value, object, (.=))
import Data.Projection.Gaps (StatusCells (..), statusCells, storedStatus)
import Data.Report (StoredGap (..))
import Data.Text (Text)
import Data.Tsv (Cell (..), Result (..), tsv)
import State.Category.Fuel (parseByName)
import State.Run.Gap (gapKindText, gapSourceText, severityText)
import State.Run.GapCluster (rootStatus)
import State.Run.GapReport (
    Format (..),
    LoggedGap (..),
    ReportedGap (..),
    reportVersion,
 )
import State.Run.GapReport qualified as GapReport
import State.Run.Id (EventRef (..), eventRefText, parseRunId, runIdText)
import State.Show (jsonText)
import State.Step.Artifact (parseRepo, repoText)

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

{- | The rows as 'State.Run.GapReport.schemaName' states them: each gap's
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
