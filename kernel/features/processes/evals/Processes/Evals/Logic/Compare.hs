-- | Whether one eval run is clearly worse or better than another.
module Processes.Evals.Logic.Compare (
    outcome,
    Comparable,
    comparable,
    verdict,
    savable,
    oneErrorIn,
) where

import Control.Monad (when)
import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Ratio ((%))
import Numeric.Natural (Natural)
import Processes.Evals.Data.Derived.Outcome (
    Direction (..),
    Doubt (..),
    Outcome (..),
    Reason (..),
    Side (..),
    Verdict (..),
 )
import Processes.Evals.Data.Derived.Run (
    CaseCounts (..),
    Run (..),
    Runs (..),
    passes,
    trials,
 )
import Processes.Evals.Logic.ExactTest (Stratum (..), lean, pValue)

{- | A change against the baseline is confirmed only when the run of the
branch's start shows the same one.
-}
outcome :: Runs -> Outcome
outcome runs = case verdict <$> comparable runs.baseline runs.now of
    Left reason -> CannotCompare reason
    Right NoneSeen -> NotSignificant
    Right (Changed direction) -> case runs.start of
        Nothing -> Significant direction
        Just start ->
            confirm direction (verdict <$> comparable (Just start) runs.now)

confirm :: Direction -> Either Reason Verdict -> Outcome
confirm direction = \case
    Left reason -> Unconfirmed direction (StartUnfit reason)
    Right NoneSeen -> Unconfirmed direction StartShowsNone
    Right (Changed again)
        | again == direction -> Confirmed direction
        | otherwise -> Unconfirmed direction StartShowsOpposite

-- | Two runs that measured the same thing: only 'comparable' makes one.
newtype Comparable = Comparable [Stratum]

-- | An earlier run and this one, when they measured the same thing and few trials broke.
comparable :: Maybe Run -> Run -> Either Reason Comparable
comparable earlier now = do
    before <- maybe (Left NoBaseline) Right earlier
    when (measured before /= measured now) $ Left OtherCases
    when (before.graderVersion /= now.graderVersion) $
        Left (OtherGrader before.graderVersion now.graderVersion)
    when (before.model /= now.model) $ Left (OtherModel before.model now.model)
    fewErrors Now now
    fewErrors Then before
    pure . Comparable . toList $
        Map.intersectionWith stratum before.cases now.cases
  where
    measured run = (run.suite, run.casesTree, Map.keysSet run.cases)
    stratum before after =
        Stratum {baseline = passes before, now = passes after}

{- | Significant at p of 1 in 20 or less. The test's own sum gives the
direction, never the points: cases with unequal trials can make those differ.
-}
verdict :: Comparable -> Verdict
verdict (Comparable strata)
    | pValue strata > 1 % 20 = NoneSeen
    | otherwise = case lean strata of
        GT -> Changed Worse
        LT -> Changed Better
        EQ -> NoneSeen

-- | The run, when few enough of its trials broke to be a baseline.
savable :: Run -> Either Reason Run
savable run = run <$ fewErrors Now run

-- | Refuses a run with more than one trial in 'oneErrorIn' in error.
fewErrors :: Side -> Run -> Either Reason ()
fewErrors side run = when (errors * oneErrorIn > total) $ Left (TooManyErrors side errors total)
  where
    counts = toList run.cases
    errors = sum (map (.error) counts)
    total = sum (map trials counts)

-- | One trial in this many may end in an error, no more.
oneErrorIn :: Natural
oneErrorIn = 10
