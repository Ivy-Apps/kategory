{-# LANGUAGE DerivingVia #-}

-- | What a comparison of eval runs prints.
module Processes.Evals.View.Report (report, reasonText) where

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
import Engine.Graph.Flow (AgentRole, roleText)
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
    CaseResult (..),
    ClientVersion (..),
    GraderVersion (..),
    Run (..),
    Runs (..),
    Tally (..),
    asked,
    countsOf,
    passes,
 )
import Shared.Show (counted, table, tshow)
import Shared.Stored.StepArtifact (shortSha)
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
        ("against " <> startOf runs <> ":")
            : foldMap (comparison out runs.now) runs.start

modelLine :: Runs -> Text
modelLine runs =
    "model: "
        <> measuredBy runs.now
        <> " (baseline: "
        <> maybe "none" measuredBy runs.baseline
        <> ")"
  where
    measuredBy run = modelText run.model <> ", client " <> clientText run.client
    clientText (ClientVersion version) = version

-- | How this run differs from an earlier one, the moved cases first.
comparison :: FilePath -> Run -> Run -> [Text]
comparison out now before =
    movedLines out (Map.mapMaybe id changes)
        <> notComparedLines (Map.keys (Map.filter isNothing changes))
        <> roleLines (Map.intersectionWith (,) before.cases now.cases)
        <> ["passes: " <> maybe noneGraded sizeText (total changes)]
  where
    changes = passChanges before now
    sizeText change = wordText change <> ", " <> pointsText change

-- | The cases whose share of passes changed, the largest change first.
movedLines :: FilePath -> Map CaseId Change -> [Text]
movedLines out changes = case Map.toList (Map.filter ((/= 0) . shift) changes) of
    [] -> ["moved: none"]
    moved ->
        "moved:"
            : map ("  " <>) (table (map row (sortOn (Down . abs . shift . snd) moved)))
  where
    row (CaseId name, change) =
        [name, slashText change, Text.pack (out </> Text.unpack name)]

notComparedLines :: [CaseId] -> [Text]
notComparedLines = \case
    [] -> []
    ids ->
        [ "not compared, as every trial of a side ended in an error: "
            <> Text.intercalate ", " [name | CaseId name <- ids]
        ]

-- | How often each role found the bug, and stayed quiet on the fixed twin.
roleLines :: Map CaseId (CaseResult, CaseResult) -> [Text]
roleLines = map line . Map.toList . Map.fromListWith (<>) . foldMap rates
  where
    line (role, rate) =
        roleText role
            <> ": found "
            <> rateText rate.found
            <> ", quiet "
            <> rateText rate.quiet
    rateText = maybe "not compared" slashText

rates :: (CaseResult, CaseResult) -> [(AgentRole, Rates)]
rates = \case
    (Pair _ found quiet _, Pair role foundNow quietNow _) ->
        [ (role, Rates {found = changeOf found foundNow, quiet = changeOf quiet quietNow})
        ]
    (FirstCall _, _) -> []
    (_, FirstCall _) -> []

data Rates = Rates {found :: Maybe Change, quiet :: Maybe Change}
    deriving stock (Generic)
    deriving (Semigroup) via Generically Rates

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
        "confirmed: " <> than direction <> " and " <> startOf runs <> " on these cases"
    Unconfirmed direction doubt ->
        "not confirmed: "
            <> than direction
            <> ", not confirmed against "
            <> startOf runs
            <> doubtText doubt
  where
    than direction = directionText direction <> " than " <> baselineOf runs
    directionText = \case
        Worse -> "worse"
        Better -> "better"
    doubtText = \case
        StartUnfit reason -> ", cannot compare: " <> reasonText "the branch's start" reason
        -- The start's own counts are printed above.
        StartShowsNone -> ""
        StartShowsOpposite -> ""

baselineOf :: Runs -> Text
baselineOf runs = "the baseline" <> foldMap commit runs.baseline
  where
    commit run = " of " <> shortSha run.mainCommit

startOf :: Runs -> Text
startOf runs = "the branch's start" <> foldMap commit runs.start
  where
    commit run = " " <> shortSha run.mainCommit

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
            <> " ended in an error, more than one in ten"
  where
    differs what before now =
        "the " <> what <> " is " <> now <> ", but " <> before <> " for " <> earlier
    sideText = \case
        Now -> "this run"
        Then -> earlier

modelText :: ModelId -> Text
modelText (ModelId model) = model

-- | Hits before and now, where both sides asked: only 'changeOf' makes one.
data Change = Change {before :: Tally, now :: Tally}
    deriving stock (Eq, Generic)
    deriving (Semigroup) via Generically Change

changeOf :: Tally -> Tally -> Maybe Change
changeOf before now
    | asked before == 0 || asked now == 0 = Nothing
    | otherwise = Just Change {before, now}

-- | Each case's passes, or nothing for one that a side did not grade.
passChanges :: Run -> Run -> Map CaseId (Maybe Change)
passChanges before now = Map.intersectionWith (changeOf `on` graded) before.cases now.cases
  where
    graded = passes . countsOf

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
