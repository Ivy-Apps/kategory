-- | Whether a review found its pair's bug and left the twin alone, and what a full run of them says.
module Processes.Evals.Logic.ReviewGrade (
    reviewGraderVersion,
    trialsPerSide,
    scorePair,
    SideScore (..),
    caseCounts,
    barVerdict,
    BarVerdict (..),
    foundNeeded,
    quietNeeded,
    fullSide,
    namesBug,
    isHit,
    blocks,
    isPosted,
) where

import Control.Monad (filterM)
import Data.Char (isAlphaNum)
import Data.Either (isRight)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Api (blocking)
import Numeric.Natural (Natural)
import Processes.Evals.Data.Derived.Review (
    ReviewCase (..),
    ReviewFinding (..),
    ReviewPlacement (..),
    ReviewTrial (..),
    Sides (..),
    UnknownReportWord,
 )
import Processes.Evals.Data.Derived.Run (
    CaseCounts (..),
    GraderVersion (..),
    trials,
 )
import Shared.Stored.StepArtifact (NonBlank, nonBlankText)

-- | Raise it when the same trial would now count differently. A change in "Processes.Evals.View.ReviewTrial" can do that too.
reviewGraderVersion :: GraderVersion
reviewGraderVersion = GraderVersion 2

-- | How often each side of a pair is reviewed. The workflow asks for it.
trialsPerSide :: Natural
trialsPerSide = 3

-- | How a side's trials ended: a pass is a bug found, or a twin left quiet.
data SideScore = SideScore
    { passed :: Natural
    , missed :: Natural
    -- ^ Its review finished: it left the bug out, or raised a false alarm.
    , unfinished :: Natural
    , uncounted :: Natural
    -- ^ It cannot be graded: lost, or a word in it is unknown.
    }
    deriving stock (Eq, Show)

instance Semigroup SideScore where
    a <> b =
        SideScore
            { passed = a.passed + b.passed
            , missed = a.missed + b.missed
            , unfinished = a.unfinished + b.unfinished
            , uncounted = a.uncounted + b.uncounted
            }

instance Monoid SideScore where
    mempty = SideScore {passed = 0, missed = 0, unfinished = 0, uncounted = 0}

-- | An unfinished review counts against the reviewer.
caseCounts :: SideScore -> CaseCounts
caseCounts score =
    CaseCounts
        { pass = score.passed
        , fail = score.missed + score.unfinished
        , error = score.uncounted
        }

-- | A pair's trials, scored. The scores of all pairs merge into the run's.
scorePair :: ReviewCase -> Sides [ReviewTrial] -> Sides SideScore
scorePair case' tried =
    Sides
        { bug = scoreSide (any (isHit case')) tried.bug
        , twin = scoreSide null tried.twin
        }

data BarVerdict = Pass | Fail | NoVerdict
    deriving stock (Eq, Show)

-- | The bar was set for a full run, so a trial short, or one over, gives no verdict.
barVerdict :: Sides SideScore -> BarVerdict
barVerdict score
    | not (all isFull score) = NoVerdict
    | score.bug.passed >= foundNeeded && score.twin.passed >= quietNeeded = Pass
    | otherwise = Fail
  where
    isFull side = side.uncounted == 0 && trials (caseCounts side) == fullSide

-- | The trials of a side in a full run: 10 pairs.
fullSide :: Natural
fullSide = 10 * trialsPerSide

-- | The bugs a run must find of 'fullSide'.
foundNeeded :: Natural
foundNeeded = 20

-- | The twin trials that must stay quiet of 'fullSide', so at most 6 false alarms.
quietNeeded :: Natural
quietNeeded = 24

-- | The score of trials that pass when what they posted as a proven Blocker or Major does.
scoreSide :: ([ReviewFinding] -> Bool) -> [ReviewTrial] -> SideScore
scoreSide passes = foldMap scoreTrial
  where
    scoreTrial = \case
        Lost -> mempty {uncounted = 1}
        Unfinished _ -> mempty {unfinished = 1}
        Finished findings -> either (const mempty {uncounted = 1}) graded (filterM blocks findings)
    graded blockers
        | passes blockers = mempty {passed = 1}
        | otherwise = mempty {missed = 1}

-- | Whether the review posts it as a proven Blocker or Major.
blocks :: ReviewFinding -> Either UnknownReportWord Bool
blocks finding = do
    severity <- finding.severity
    placement <- finding.placement
    pure (isRight (blocking severity) && isPosted placement)

-- | A pr-review posts only a proven finding in these places.
isPosted :: ReviewPlacement -> Bool
isPosted = \case
    Inline -> True
    FileLevel -> True
    Summary -> True
    Disproved -> False
    Unproven -> False
    Unsettled -> False

isHit :: ReviewCase -> ReviewFinding -> Bool
isHit case' finding =
    finding.path `elem` case'.files
        && any (namesBug case') [finding.title, finding.why]

-- | Whether the text has one of the case's words.
namesBug :: ReviewCase -> Text -> Bool
namesBug case' text = any (`isWordOf` text) case'.words

{- | Whether the text has it as a whole word, case ignored: no letter, digit
or underscore touches it. So @arg@ is in @--arg=1@ and not in @target@.
Backticks are ignored too, as a model may put a part of a phrase in a code span.
-}
isWordOf :: NonBlank -> Text -> Bool
isWordOf word =
    any standsAlone
        . Text.breakOnAll folded
        . Text.toCaseFold
        . Text.filter (/= '`')
  where
    folded = Text.toCaseFold (nonBlankText word)
    standsAlone (before, from) =
        not (any (inWord . snd) (Text.unsnoc before))
            && not (any (inWord . fst) (Text.uncons (Text.drop (Text.length folded) from)))
    inWord c = isAlphaNum c || c == '_'
