{- | The page of a review eval's run, in GitHub's Markdown, for anyone to read.
What a model wrote stands in a fence or a code span, with its control
characters escaped.
-}
module Processes.Evals.View.ReviewReport (
    ReviewReport,
    DatedRun (..),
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
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day)
import Facts.Review.Api (codeFenced, codeSpan, severityText)
import Numeric.Natural (Natural)
import Processes.Evals.Data.Derived.Outcome (Direction (..), Verdict (..))
import Processes.Evals.Data.Derived.Review (
    PairSide,
    ReviewFinding (..),
    ReviewTrial (..),
    ReviewedPair (..),
    Sides (..),
    TrialName (..),
    TrialResult (..),
    TrialUse (..),
    UnfinishedReason (..),
    UnknownReportWord (..),
    eachSide,
    placementText,
    sideText,
    wentLooking,
 )
import Processes.Evals.Data.Derived.Run (
    CaseCounts (..),
    CaseId (..),
    Run (client, mainCommit, model),
    Tokens (..),
    trials,
 )
import Processes.Evals.Logic.Compare (comparable, verdict)
import Processes.Evals.Logic.ReviewGrade (
    BarVerdict (..),
    SideScore (..),
    barVerdict,
    blocks,
    caseCounts,
    foundNeeded,
    fullSide,
    isHit,
    isPosted,
    quietNeeded,
 )
import Processes.Evals.Logic.ReviewRun (
    daysOf,
    ofSide,
    onOneDay,
    pairScore,
    sideTrials,
    trialOf,
    usesOf,
    wantedTrials,
 )
import Processes.Evals.View.Report (comparison, ranOnText, reasonText)
import Processes.Evals.View.ReviewTrial (unfinishedText)
import Shared.MarkdownTable (table)
import Shared.Show (controlsEscaped, counted, jsonText, onOneLine, utf8Bytes)
import Shared.Stored.FilePath (pathText)
import Shared.Stored.StepArtifact (shaText)
import Shared.Stored.Words (tshow)

-- | The verdict with all it rests on, then each posted finding as a block of its own.
data ReviewReport = ReviewReport {summary :: Text, findings :: [Text]}

-- | A run to print beside another, with the days its trials ran.
data DatedRun = DatedRun {run :: Run, days :: Set Day}

-- | One trial of a pair's side. None came back of a lost one.
data ShownTrial = ShownTrial
    { pair :: CaseId
    , side :: PairSide
    , trial :: TrialName
    , result :: Maybe TrialResult
    , meaning :: ReviewFinding -> Text
    -- ^ What a finding of a finished review counts for on this side of its pair.
    }

{- | The report of the run in this folder, beside an earlier one if asked. The
run is the one counted from these pairs.
-}
reviewReport ::
    FilePath ->
    Run ->
    NonEmpty ReviewedPair ->
    Maybe DatedRun ->
    ReviewReport
reviewReport folder run pairs earlier =
    ReviewReport
        { summary =
            foldMap (<> "\n\n") $
                [ "# " <> verdictText (foldMap pairScore pairs)
                , barText
                , "Made with " <> madeWith now <> "."
                , usedText uses
                , Text.stripEnd (pairTable pairs)
                ]
                    <> foldMap (besideText folder now) earlier
                    <> [ "This eval shows large breaks only. A fall from 90% to 70% of bugs found\
                         \ still passes the bar in about 3 of 4 runs."
                       ]
                    <> listed
                        "Not finished, so counted against the review"
                        (foldMap unfinishedLine shown)
                    <> listed
                        "Not as the eval asks, so the run has no verdict"
                        (foldMap uncountedLines shown)
                    <> listed
                        "Went looking: an agent named this suite or the real repository, where the answers are"
                        [placeText one | one <- shown, any (wentLooking . (.use)) one.result]
                    <> [if null findings then "No finding was posted." else "## Posted findings"]
        , findings
        }
  where
    uses = foldMap usesOf pairs
    now = DatedRun {run, days = daysOf uses}
    shown = foldMap shownTrials pairs
    findings = foldMap postedFindings shown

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
    ends =
        drop
            1
            (scanl (+) (utf8Bytes report.summary + noteRoom) (map utf8Bytes report.findings))
    leftOut =
        counted
            (length report.findings - length shown)
            "more finding is"
            "more findings are"
            <> " in the full report, as this page has a size limit.\n"
    noteRoom = 200

-- | In bytes. GitHub shows no job summary over 1 MiB.
pageLimit :: Natural
pageLimit = 1_000_000

-- | The trials to run, as a GitHub matrix's list: a JSON object each.
trialList :: NonEmpty CaseId -> Text
trialList pairs =
    jsonText (toJSON (foldMap ofPair pairs)) <> "\n"
  where
    ofPair (CaseId pair) =
        [ object ["case" .= pair, "side" .= sideText side, "trial" .= trial]
        | side <- toList eachSide
        , TrialName trial <- wantedTrials
        ]

-- * The verdict

-- | One line, such as @FAIL: found 14 of 30 (9 unfinished), false alarms 3 of 30@.
verdictText :: Sides SideScore -> Text
verdictText score =
    word
        <> ": found "
        <> foundText score.bug
        <> ", false alarms "
        <> alarmsText score.twin
  where
    word = case barVerdict score of
        Pass -> "PASS"
        Fail -> "FAIL"
        NoVerdict -> "NO VERDICT"

barText :: Text
barText =
    "The bar: at least "
        <> ofFull foundNeeded
        <> " bugs found, and at most "
        <> ofFull (fullSide - quietNeeded)
        <> " false alarms."
  where
    ofFull n = tshow n <> " of " <> tshow fullSide

foundText, alarmsText :: SideScore -> Text
foundText side = sharedText side side.passed
alarmsText side = sharedText side (caseCounts side).fail

-- | This many of the side's trials, and those that did not end as a trial should.
sharedText :: SideScore -> Natural -> Text
sharedText side n = tshow n <> " of " <> tshow (trials (caseCounts side)) <> aside
  where
    aside = case notes of
        [] -> ""
        _ : _ -> " (" <> Text.intercalate ", " notes <> ")"
    notes =
        [ tshow count <> " " <> what
        | (count, what) <-
            [(side.unfinished, "unfinished"), (side.uncounted, "not counted")]
        , count > 0
        ]

madeWith :: DatedRun -> Text
madeWith DatedRun {run, days} =
    "harness commit "
        <> code (shaText run.mainCommit)
        <> " on "
        <> daysText
        <> ", "
        <> code (ranOnText run.model run.client)
  where
    daysText
        | Set.null days = "no known day"
        | otherwise =
            Text.intercalate " and " (map tshow (Set.toAscList days)) <> " (UTC)"

usedText :: [TrialUse] -> Text
usedText uses =
    "Tokens: "
        <> tshow tokens.input
        <> " input, of them "
        <> tshow tokens.cacheRead
        <> " read from the cache and "
        <> tshow tokens.cacheWrite
        <> " written to it, and "
        <> tshow tokens.output
        <> " output. Cost: $"
        <> Text.pack (formatScientific Fixed (Just 2) (sum (map (.cost) uses)))
        <> " by the client's own sum, up to double at peak."
  where
    tokens = foldMap (.tokens) uses

pairTable :: NonEmpty ReviewedPair -> Text
pairTable = table ["Pair", "Bug found", "False alarms", "Note"] . map row . toList
  where
    row pair =
        let score = pairScore pair
            CaseId name = pair.caseId
         in [code name, foundText score.bug, alarmsText score.twin, note score.bug]
    -- Only a finished trial can miss by its words: an unfinished one never counts as found.
    note bug
        | bug.passed == 0 && bug.missed > 0 =
            "read its findings: the words may be wrong"
        | otherwise = ""

-- * Beside an earlier run

besideText :: FilePath -> DatedRun -> DatedRun -> [Text]
besideText folder now before =
    [ "## Beside an earlier run"
    , "Earlier: " <> madeWith before <> ".\n\nThis run: " <> madeWith now <> "."
    ]
        <> [ "**Warning: the trials of both runs are not known to be all of one day.** A model can\
             \ change and keep its name, so a difference may not come from the harness."
           | not (onOneDay now.days before.days)
           ]
        <> toList
            (compared <$> eachSide <*> Sides {bug = "Bugs found", twin = "Twins left quiet"})
        <> [ "\"No change seen\" is no proof that nothing broke: beside another run, a fall from 90%\
             \ to 70% of bugs found is seen about 1 time in 3."
           ]
  where
    compared side title =
        title <> ": " <> case comparable (Just (ofSide side before.run)) (ofSide side now.run) of
            Left reason -> "not compared: " <> code (reasonText "the earlier run" reason) <> "."
            Right both ->
                changeText (verdict both)
                    <> "\n\n"
                    <> fenced
                        (Text.unlines (comparison folder (ofSide side now.run) (ofSide side before.run)))
    changeText = \case
        NoneSeen -> "no change seen."
        Changed Worse -> "**significantly worse** than the earlier run."
        Changed Better -> "significantly better than the earlier run."

-- * The trials

shownTrials :: ReviewedPair -> [ShownTrial]
shownTrials pair = fold (ofSide' <$> eachSide <*> meanings <*> pair.results)
  where
    ofSide' side meaning results =
        [ ShownTrial {pair = pair.caseId, side, trial, result, meaning}
        | (trial, result) <- sideTrials results
        ]
    meanings =
        Sides
            { bug = counts (isHit pair.answer) "a hit"
            , twin = counts (const True) "a false alarm"
            }
    counts applies what finding = case blocks finding of
        Left _ -> "cannot be graded"
        Right True | applies finding -> what
        Right _ -> "not counted"

-- | As the page names it, @<pair>/<side>/<trial>@.
placeText :: ShownTrial -> Text
placeText ShownTrial {pair = CaseId pair, side, trial = TrialName trial} =
    code (Text.intercalate "/" [pair, sideText side, trial])

unfinishedLine :: ShownTrial -> [Text]
unfinishedLine shown =
    [ placeText shown <> ": " <> code (unfinishedText why)
    | Unfinished why <- [trialOf shown.result]
    ]

uncountedLines :: ShownTrial -> [Text]
uncountedLines shown = map ((placeText shown <> ": ") <>) (unasked <> ungraded)
  where
    unasked =
        ["not one of the trials the eval asks for" | shown.trial `notElem` wantedTrials]
    ungraded = case trialOf shown.result of
        Lost -> ["lost, it left no result"]
        Unfinished _ -> []
        Finished found ->
            [ "a word in its report is unknown: " <> code word
            | Left (UnknownReportWord word) <- map blocks found
            ]

-- | A block for each finding of the trial that the review posts. One with an unknown placement may be posted.
postedFindings :: ShownTrial -> [Text]
postedFindings shown = case trialOf shown.result of
    Finished found -> posted shown.meaning found
    Unfinished (FellShort _ found) -> posted (const "not counted, unfinished") found
    Unfinished NoReviewBegan -> []
    Lost -> []
  where
    posted meaning =
        map (block meaning) . filter (either (const True) isPosted . (.placement))
    block meaning finding =
        Text.intercalate
            ", "
            [ placeText shown
            , code (word severityText finding.severity)
            , code (word placementText finding.placement)
            , code (pathText finding.path)
            , meaning finding
            ]
            <> ":\n\n"
            <> fenced (finding.title <> "\n\n" <> finding.why)
            <> "\n\n"
    word = either (\(UnknownReportWord unknown) -> unknown)

-- * Markdown

listed :: Text -> [Text] -> [Text]
listed title = \case
    [] -> []
    items -> ["## " <> title, Text.intercalate "\n" (map ("- " <>) items)]

code :: Text -> Text
code = codeSpan . controlsEscaped . onOneLine

fenced :: Text -> Text
fenced = codeFenced . controlsEscaped
