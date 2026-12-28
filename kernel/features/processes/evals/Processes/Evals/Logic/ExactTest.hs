{- | The exact conditional Cochran-Mantel-Haenszel test, two-sided, as R's
@mantelhaen.test(exact = TRUE)@ computes it. Each case is a stratum. Given the
passes both runs have together in each case, it counts every way they could
have fallen on the two runs if nothing had changed.

It works in whole numbers. R works in doubles and so counts an outcome a hair
likelier than the observed one as a tie. Here a tie is exact.
-}
module Processes.Evals.Logic.ExactTest (Stratum (..), pValue, lean) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ratio ((%))
import Numeric.Natural (Natural)
import Processes.Evals.Data.Derived.Run (Tally (..), asked)

-- | One case, as both runs graded it.
data Stratum = Stratum {baseline :: Tally, now :: Tally}
    deriving stock (Eq, Show)

-- | How likely luck alone gives an outcome no likelier than the observed one.
pValue :: [Stratum] -> Rational
pValue strata = sum (Map.filter (<= observed) ways) % sum ways
  where
    ways = foldr (convolve . stratumWays) (Map.singleton 0 1) strata
    -- Never missing: the observed passes are one of the ways.
    observed = Map.findWithDefault 0 (baselinePasses strata) ways

-- | The baseline's passes against what luck gives it on average: 'GT' when it did better than this run.
lean :: [Stratum] -> Ordering
lean strata = compare (toRational (baselinePasses strata)) (sum (map expected strata))

baselinePasses :: [Stratum] -> Natural
baselinePasses = sum . map (.baseline.hits)

-- | The baseline's mean share of a case's passes. A case nobody graded has none.
expected :: Stratum -> Rational
expected stratum = case asked both of
    0 -> 0
    total -> toInteger (asked stratum.baseline * both.hits) % toInteger total
  where
    both = stratum.baseline <> stratum.now

-- | In how many ways the baseline can get each number of passes.
type Ways = Map Natural Integer

-- | The hypergeometric weights of one case.
stratumWays :: Stratum -> Ways
stratumWays stratum =
    Map.fromList
        [ (k, choose before k * choose after (hits - k))
        | k <- [hits - min hits after .. min hits before]
        ]
  where
    before = asked stratum.baseline
    after = asked stratum.now
    hits = stratum.baseline.hits + stratum.now.hits

-- | The ways of two independent groups of cases together.
convolve :: Ways -> Ways -> Ways
convolve a b =
    Map.fromListWith
        (+)
        [(i + j, x * y) | (i, x) <- Map.toList a, (j, y) <- Map.toList b]

-- | The binomial coefficient, for @k <= n@.
choose :: Natural -> Natural -> Integer
choose n k =
    product [toInteger (n - k) + 1 .. toInteger n] `div` product [1 .. toInteger k]
