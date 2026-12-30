{-# LANGUAGE DerivingVia #-}

-- | What a comparison of eval runs prints.
module Processes.Evals.View.Report (report, comparison, reasonText, ranOnText) where

import Data.Foldable (fold)
import Data.Function (on)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Ord (Down (..))
import Data.Ratio ((%))
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Span (ModelId (..))
import GHC.Generics (Generic, Generically (..))
import Processes.Evals.Data.Derived.Outcome (
    Direction (..),
    Doubt (..),
    Outcome (..),
    Reason (..),
    Side (..),
 )
import Processes.Evals.Data.Derived.Run (
    CaseId (..),
    ClientVersion (..),
    GraderVersion (..),
    Run (..),
    Runs (..),
    Tally (..),
    asked,
    passes,
 )
import Processes.Evals.Logic.Compare (oneErrorIn)
import Shared.Layout (table)
import Shared.Show (counted)
import Shared.Stored.StepArtifact (shortSha)
import Shared.Stored.Words (tshow)
import System.FilePath ((</>))

{- | The report of a run whose transcripts lie in this folder, one folder a
case: the models, each comparison the outcome rests on, then the verdict. A
last line that opens with @significant change:@ tells the runner that a second
run, of the branch's start, is due.
-}
report :: FilePath -> Runs -> Outcome -> Text
report out runs outcome =
    Text.unlines $ [modelLine runs] <> compared <> [verdictLine runs outcome]
  where
    compared = case outcome of
        CannotCompare _ -> []
        NotSignificant -> withBaseline
        Significant _ -> withBaseline
        Unconfirmed _ (StartUnfit _) -> withBaseline
        Unconfirmed _ StartShowsNone -> withBaseline <> withStart
        Unconfirmed _ StartShowsOpposite -> withBaseline <> withStart
        Confirmed _ -> withBaseline <> withStart
    withBaseline = foldMap (comparison out runs.now) runs.baseline
    withStart =
        ("against " <> startOf runs.start <> ":")
            : foldMap (comparison out runs.now) runs.start

modelLine :: Runs -> Text
modelLine runs =
    "model: "
        <> measuredBy runs.now
        <> " (baseline: "
        <> maybe "none" measuredBy runs.baseline
        <> ")"
  where
    measuredBy run = ranOnText run.model run.client

-- | How this run differs from an earlier one, the moved cases first.
comparison :: FilePath -> Run -> Run -> [Text]
comparison out now before =
    movedLines out (Map.mapMaybe id changes)
        <> (notComparedLines . Map.keys . Map.filter isNothing $ changes)
        <> ["passes: " <> maybe noneGraded sizeText (total changes)]
  where
    changes = passChanges before now
    sizeText change = wordText change <> ", " <> pointsText change

-- | The cases whose share of passes changed, the largest change first.
movedLines :: FilePath -> Map CaseId Change -> [Text]
movedLines out changes = case Map.toList (Map.filter ((/= 0) . shift) changes) of
    [] -> ["moved: none"]
    moved -> "moved:" : rows moved
  where
    rows = map ("  " <>) . table . map row . sortOn (Down . abs . shift . snd)
    row (CaseId name, change) =
        [name, slashText change, Text.pack (out </> Text.unpack name)]

notComparedLines :: [CaseId] -> [Text]
notComparedLines = \case
    [] -> []
    ids ->
        [ "not compared, as every trial of a side ended in an error: "
            <> Text.intercalate ", " [name | CaseId name <- ids]
        ]

-- | The last line, whose opening words the runner reads.
verdictLine :: Runs -> Outcome -> Text
verdictLine runs = \case
    CannotCompare reason -> "cannot compare: " <> reasonText "the baseline" reason
    NotSignificant ->
        "no significant change seen: "
            <> maybe noneGraded marginText (total . (`passChanges` runs.now) =<< runs.baseline)
    Significant direction ->
        "significant change: " <> than direction <> " on these cases"
    Confirmed direction ->
        "confirmed: "
            <> than direction
            <> " and "
            <> startOf runs.start
            <> " on these cases"
    Unconfirmed direction doubt ->
        "not confirmed: "
            <> than direction
            <> ", not confirmed against "
            <> startOf runs.start
            <> doubtText doubt
  where
    than direction = directionText direction <> " than " <> baselineOf runs.baseline
    directionText = \case
        Worse -> "worse"
        Better -> "better"
    doubtText = \case
        StartUnfit reason -> ", cannot compare: " <> reasonText "the branch's start" reason
        -- The start's own counts are printed above.
        StartShowsNone -> ""
        StartShowsOpposite -> ""

baselineOf :: Maybe Run -> Text
baselineOf baseline = "the baseline" <> commitAfter " of " baseline

startOf :: Maybe Run -> Text
startOf start = "the branch's start" <> commitAfter " " start

commitAfter :: Text -> Maybe Run -> Text
commitAfter link = foldMap ((link <>) . shortSha . (.mainCommit))

-- | Why two runs cannot be compared, with the words for the earlier one.
reasonText :: Text -> Reason -> Text
reasonText earlier = \case
    NoBaseline -> "there is no baseline yet"
    OtherCases -> "the cases are not those of " <> earlier
    OtherGrader (GraderVersion before) (GraderVersion now) ->
        differs "grader version" (tshow before) (tshow now)
    OtherModel before now -> differs "model" (modelText before) (modelText now)
    TooManyErrors side errors all' ->
        tshow errors
            <> " of "
            <> counted (fromIntegral all') "trial" "trials"
            <> " of "
            <> sideText side
            <> " ended in an error, more than 1 in "
            <> tshow oneErrorIn
  where
    differs what before now =
        "the " <> what <> " is " <> now <> ", but " <> before <> " for " <> earlier
    sideText = \case
        Now -> "this run"
        Then -> earlier

-- | What an agent ran on.
ranOnText :: ModelId -> ClientVersion -> Text
ranOnText model (ClientVersion client) = modelText model <> ", client " <> client

modelText :: ModelId -> Text
modelText (ModelId model) = model

-- | Hits before and now, where both sides asked: only 'changeOf' makes one.
data Change = Change {before :: Tally, now :: Tally}
    deriving stock (Generic)
    deriving (Semigroup) via Generically Change

changeOf :: Tally -> Tally -> Maybe Change
changeOf before now
    | asked before == 0 || asked now == 0 = Nothing
    | otherwise = Just Change {before, now}

-- | Each case's passes, or nothing for one that a side did not grade.
passChanges :: Run -> Run -> Map CaseId (Maybe Change)
passChanges before now = Map.intersectionWith (changeOf `on` passes) before.cases now.cases

-- | Over the cases graded on both sides, so a case that broke on one moves no points.
total :: Map CaseId (Maybe Change) -> Maybe Change
total = fold

-- | How far the share of hits rose, from -1 to 1.
shift :: Change -> Rational
shift change = share change.now - share change.before
  where
    share tally = toInteger tally.hits % toInteger (asked tally)

noneGraded :: Text
noneGraded = "no case was graded on both sides"

slashText :: Change -> Text
slashText change = tallyText change.before <> " to " <> tallyText change.now
  where
    tallyText tally = tshow tally.hits <> "/" <> tshow (asked tally)

wordText :: Change -> Text
wordText change = ofText change.before <> " to " <> ofText change.now

ofText :: Tally -> Text
ofText tally = tshow tally.hits <> " of " <> tshow (asked tally)

pointsText :: Change -> Text
pointsText change = counted points "point" "points" <> direction
  where
    points = floor (100 * abs (shift change) + 1 / 2)
    direction = case compare (shift change) 0 of
        LT -> " down"
        EQ -> ""
        GT -> " up"

{- | A change that is not significant, and how far luck alone could move it.
The margin is the 95% one of two shares at their worst case, one half each. It
takes all trials as one lot and ignores the split by case, which the test does
not: a size to read the points by, never the verdict.
-}
marginText :: Change -> Text
marginText change =
    counts
        <> ", "
        <> pointsText change
        <> ", give or take "
        <> tshow margin
        <> "; a loss in a few cases can hide"
  where
    counts
        | asked change.before == asked change.now =
            tshow change.before.hits <> " to " <> ofText change.now
        | otherwise = wordText change
    margin = round (100 * 1.96 * sqrt (spread change.before + spread change.now)) :: Int
    spread tally = 0.25 / fromIntegral (asked tally) :: Double
