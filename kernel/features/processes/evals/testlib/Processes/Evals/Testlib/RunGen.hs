-- | Generators of eval runs.
module Processes.Evals.Testlib.RunGen (genRun, genRerun, genTokens, upTo) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Engine.Run.Stored.Span (ModelId (..))
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Evals.Api (
    CaseCounts (..),
    CaseId (..),
    ClientVersion (..),
    GraderVersion (..),
    Run (..),
    SuiteName (..),
    Tokens (..),
    TreeId (..),
    trials,
 )
import Shared.Testlib.ArtifactGen (genHex, genSha)

-- | A run of 1 to 12 cases, each with at least one trial. At most one trial in ten broke.
genRun :: Gen Run
genRun = do
    ids <- Gen.set (Range.linear 1 12) genCaseId
    Run (SuiteName "first")
        <$> genSha
        <*> Gen.element [ModelId "claude-haiku-5-5", ModelId "claude-opus-5-6"]
        <*> Gen.element [ClientVersion "2.1.350", ClientVersion "2.1.357"]
        <*> (TreeId <$> genHex 40)
        <*> (GraderVersion <$> Gen.integral (Range.linear 1 9))
        <*> genCases ids
        <*> genTokens

-- | The same cases on the same grader and model, counted anew: comparable with the run.
genRerun :: Run -> Gen Run
genRerun run = do
    cases <- genCases (Map.keysSet run.cases)
    tokens <- genTokens
    pure run {cases, tokens}

{- | Counts for each case. A run does badly, well or anyhow as a whole, so two of
them often differ clearly.
-}
genCases :: Set CaseId -> Gen (Map CaseId CaseCounts)
genCases ids = do
    genPasses <-
        Gen.element [upTo . (`div` 4), upTo, \n -> (n -) <$> upTo (n `div` 4)]
    graded <- sequenceA (Map.fromSet (const (genGraded genPasses)) ids)
    broken <- upTo (sum (Map.map trials graded) `div` 10)
    hit <- take (fromIntegral broken) <$> Gen.shuffle (Map.keys graded)
    pure (foldr (Map.adjust breakOne) graded hit)

genGraded :: (Natural -> Gen Natural) -> Gen CaseCounts
genGraded genPasses = do
    graded <- Gen.integral (Range.linear 1 8)
    pass <- genPasses graded
    pure CaseCounts {pass, fail = graded - pass, error = 0}

-- | One graded trial ends in an error instead.
breakOne :: CaseCounts -> CaseCounts
breakOne counts
    | counts.fail > 0 = counts {fail = counts.fail - 1, error = counts.error + 1}
    | otherwise = counts {pass = counts.pass - 1, error = counts.error + 1}

genCaseId :: Gen CaseId
genCaseId =
    CaseId
        <$> Gen.text (Range.linear 1 8) (Gen.element ('-' : ['a' .. 'z'] <> ['0' .. '9']))

genTokens :: Gen Tokens
genTokens = do
    cacheRead <- count
    cacheWrite <- count
    uncached <- count
    output <- count
    pure
        Tokens
            { input = uncached + cacheRead + cacheWrite
            , cacheRead
            , cacheWrite
            , output
            }
  where
    count = upTo 9000000

upTo :: Natural -> Gen Natural
upTo most = Gen.integral (Range.linear 0 most)
