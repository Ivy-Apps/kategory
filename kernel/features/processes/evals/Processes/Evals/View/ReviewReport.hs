{- | The page of a review eval's run, in GitHub's Markdown, for anyone to read.
What a model wrote stands in a fence or a code span, with its control
characters escaped.
-}
module Processes.Evals.View.ReviewReport (
    ReviewReport,
    reviewReport,
    fullReport,
    runPage,
    pageLimit,
    trialList,
) where

import Data.Aeson (object, toJSON, (.=))
import Data.Foldable (fold, toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Scientific (FPFormat (Fixed), formatScientific)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Api (codeFenced, codeSpan, severityText)
import Numeric.Natural (Natural)
import Processes.Evals.Data.Derived.Outcome (Direction (..), Verdict (..))
import Processes.Evals.Data.Derived.Review (
    ReviewCase,
    ReviewFinding (..),
    ReviewTrial (..),
    ReviewedPair (..),
    Sides (..),
    TrialResult (..),
    TrialUse (..),
    UnknownReportWord (..),
    placementText,
    sideNames,
 )
import Processes.Evals.Data.Derived.Run (
    CaseCounts (..),
    CaseId (..),
    Run (..),
    Tokens (..),
    trials,
 )
import Processes.Evals.Data.Derived.Transcript (Session (..))
import Processes.Evals.Logic.Compare (comparable, verdict)
import Processes.Evals.Logic.Counted (Meta (..))
import Processes.Evals.Logic.ReviewGrade (
    BarVerdict (..),
    SideScore (..),
    barVerdict,
    blocks,
    foundNeeded,
    fullSide,
    isHit,
    isPosted,
    quietNeeded,
 )
import Processes.Evals.Logic.ReviewRun (
    ReviewMeta (..),
    ofSide,
    pairScore,
    sideTrials,
    usesOf,
    wantedTrials,
 )
import Processes.Evals.View.Report (comparison, ranOnText, reasonText)
import Processes.Evals.View.ReviewTrial (unfinishedText)
import Shared.Show (controlsEscaped, counted, jsonText, onOneLine, utf8Bytes)
import Shared.Stored.FilePath (pathText)
import Shared.Stored.StepArtifact (shaText, shortSha)
import Shared.Stored.Words (tshow)

-- | The verdict with all it rests on, then each posted finding as a block of its own.
data ReviewReport = ReviewReport {summary :: Text, findings :: [Text]}

{- | The report of the run in this folder, beside an earlier one if asked. The
run is the one counted from these pairs.
-}
reviewReport ::
    FilePath ->
    ReviewMeta ->
    Run ->
    NonEmpty ReviewedPair ->
    Maybe (ReviewMeta, Run) ->
    ReviewReport
reviewReport folder meta run pairs earlier =
    ReviewReport
        { summary =
            paragraphs $
                [ "# " <> verdictText (foldMap pairScore pairs)
                , "The bar: at least "
                    <> ofFull foundNeeded
                    <> " bugs found, and at most "
                    <> ofFull (fullSide - quietNeeded)
                    <> " false alarms."
                , madeWith meta run
                , usedText (foldMap usesOf pairs)
                , pairTable pairs
                ]
                    <> foldMap (againstText folder meta run) earlier
                    <> [ "This eval shows large breaks only. A fall from 90% to 70% of bugs found\
                         \ still passes the bar in about 3 of 4 runs, and beside another run it is\
                         \ seen about 1 time in 3."
                       ]
                    <> listed "Not finished, so counted against the review" unfinished
                    <> listed "Not counted, so the run has no verdict" uncounted
                    <> listed
                        "Went looking: an agent named this suite or the real repository, where the answers are"
                        looked
                    <> [if null findings then "No finding was posted." else "## Posted findings"]
        , findings
        }
  where
    ofFull n = tshow n <> " of " <> tshow fullSide
    named = foldMap namedTrials pairs
    findings = foldMap (uncurry postedFindings) named
    unfinished = [name <> ": " <> code (unfinishedText why) | (name, (_, _, Unfinished why)) <- named]
    uncounted = [name <> ": " <> why | (name, (_, _, trial)) <- named, why <- uncountedWhy trial]
    looked =
        [ trialName pair.caseId side trial
        | pair <- toList pairs
        , (side, results) <- toList ((,) <$> sideNames <*> pair.results)
        , (trial, _) <- sideTrials results
        , result <- foldMap pure (lookup trial (resultsOf results))
        , result.use.wentLooking
        ]
    resultsOf = foldMapWithKey (\key result -> [(key, result)])

-- | Everything, for the file in the run's folder.
fullReport :: ReviewReport -> Text
fullReport report = report.summary <> fold report.findings

{- | The report as the page of a GitHub run: the summary whole, then the
findings that still fit under 'pageLimit', none of them cut.
-}
runPage :: ReviewReport -> Text
runPage report
    | utf8Bytes (fullReport report) <= pageLimit = fullReport report
    | otherwise = report.summary <> fold shown <> leftOut
  where
    shown = map fst . takeWhile ((<= pageLimit) . snd) . zip report.findings $ ends
    ends = drop 1 (scanl (+) (utf8Bytes report.summary + noteRoom) (map utf8Bytes report.findings))
    leftOut =
        counted (length report.findings - length shown) "more finding is" "more findings are"
            <> " in the full report, as this page has a size limit.\n"
    noteRoom = 200

-- | In bytes. GitHub shows no job summary over 1 MiB.
pageLimit :: Natural
pageLimit = 1_000_000
