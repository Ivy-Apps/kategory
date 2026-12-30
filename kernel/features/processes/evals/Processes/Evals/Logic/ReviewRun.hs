-- | A run of the review eval, counted from its pairs.
module Processes.Evals.Logic.ReviewRun (
    ReviewMeta (..),
    reviewRun,
    pairScore,
    sideTrials,
    trialOf,
    usesOf,
    daysOf,
    onOneDay,
    ofSide,
    wantedTrials,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (Day)
import Processes.Evals.Data.Derived.Review (
    PairSide,
    ReviewTrial (Lost),
    ReviewedPair (..),
    Sides,
    TrialName (..),
    TrialResult (..),
    TrialUse (..),
    eachSide,
    sideText,
 )
import Processes.Evals.Data.Derived.Run (CaseId (..), Run (..), SuiteName)
import Processes.Evals.Data.Derived.Transcript (Session (..))
import Processes.Evals.Logic.Counted (Meta (..))
import Processes.Evals.Logic.ReviewGrade (
    SideScore,
    caseCounts,
    reviewGraderVersion,
    scorePair,
    trialsPerSide,
 )
import Shared.Stored.Words (tshow)

-- | What a run was made from and what it ran on.
data ReviewMeta = ReviewMeta {madeFrom :: Meta, session :: Session}
    deriving stock (Eq, Show)

-- | Each side of a pair is a case of its own, @<pair>/bug@ and @<pair>/twin@.
reviewRun :: SuiteName -> ReviewMeta -> NonEmpty ReviewedPair -> Run
reviewRun suite meta pairs =
    Run
        { suite
        , mainCommit = meta.madeFrom.mainCommit
        , model = meta.session.model
        , client = meta.session.client
        , casesTree = meta.madeFrom.casesTree
        , graderVersion = reviewGraderVersion
        , cases = Map.fromList (foldMap sideCounts pairs)
        , tokens = foldMap (foldMap (.tokens) . usesOf) pairs
        }
  where
    sideCounts pair = toList (countsOf pair.caseId <$> eachSide <*> pairScore pair)
    countsOf (CaseId pair) side score =
        (CaseId (pair <> "/" <> sideText side), caseCounts score)

pairScore :: ReviewedPair -> Sides SideScore
pairScore pair =
    scorePair
        pair.answer
        (map (trialOf . snd) . sideTrials <$> pair.results)

-- | A side's trials by name: each one the eval asks for, with none for a lost one, and any other that is there.
sideTrials :: Map TrialName TrialResult -> [(TrialName, Maybe TrialResult)]
sideTrials results = Map.toList (Map.map Just results <> asked)
  where
    asked = Map.fromList [(trial, Nothing) | trial <- wantedTrials]

-- | How the trial ended, by what came back of it.
trialOf :: Maybe TrialResult -> ReviewTrial
trialOf = maybe Lost (.trial)

-- | The names of a side's trials in a full run.
wantedTrials :: [TrialName]
wantedTrials = map (TrialName . tshow) [1 .. trialsPerSide]

usesOf :: ReviewedPair -> [TrialUse]
usesOf pair = foldMap (map (.use) . Map.elems) pair.results

-- | The days that these trials ran.
daysOf :: [TrialUse] -> Set Day
daysOf = Set.fromList . map (.day)

{- | Whether all trials of two runs ran on one same day, by the days of each. A
run of no known day did not: a model's name can stay while the model moves.
-}
onOneDay :: Set Day -> Set Day -> Bool
onOneDay one other = Set.size one == 1 && one == other

-- | The run's cases on this side alone.
ofSide :: PairSide -> Run -> Run
ofSide side run = run {cases = Map.filterWithKey (\(CaseId name) _ -> isOn name) run.cases}
  where
    isOn = Text.isSuffixOf ("/" <> sideText side)
