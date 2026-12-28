-- | Generators of eval runs.
module Processes.Evals.Testlib.RunGen (genRun, genRerun) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Span (ModelId (..))
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Evals.Api (
    CaseCounts (..),
    CaseId (..),
    CaseResult (..),
    ClientVersion (..),
    GraderVersion (..),
    Run (..),
    SuiteName (..),
    Tally (..),
    Tokens (..),
    TreeId (..),
    trials,
 )
import Shared.Stored.StepArtifact (Sha (..))

{- | A run of 1 to 12 cases, all first calls or all pairs, each with at least
one trial. At most one trial in ten broke.
-}
genRun :: Gen Run
genRun = do
    ids <- Gen.set (Range.linear 1 12) genCaseId
    genRole <- Gen.element [pure Nothing, Just <$> role]
    roles <- sequenceA (Map.fromSet (const genRole) ids)
    Run
        <$> Gen.element [SuiteName "first", SuiteName "reviewer"]
        <*> (Sha <$> hash)
        <*> Gen.element [ModelId "claude-haiku-5-5", ModelId "claude-opus-5-6"]
        <*> Gen.element [ClientVersion "2.1.350", ClientVersion "2.1.357"]
        <*> (TreeId <$> hash)
        <*> (GraderVersion <$> Gen.integral (Range.linear 1 9))
        <*> genCases roles
        <*> genTokens
  where
    role = Gen.element [AgentRole "blockers-reviewer", AgentRole "tests-reviewer"]

-- | The same cases on the same grader and model, counted anew: comparable with the run.
genRerun :: Run -> Gen Run
genRerun run = do
    cases <- genCases (Map.map roleOf run.cases)
    tokens <- genTokens
    pure run {cases, tokens}
  where
    roleOf = \case
        FirstCall _ -> Nothing
        Pair role _ _ _ -> Just role

{- | Counts for each case: a pair for one with a role, else a first call. A run
does badly, well or anyhow as a whole, so two of them often differ clearly.
-}
genCases :: Map CaseId (Maybe AgentRole) -> Gen (Map CaseId CaseResult)
genCases roles = do
    genPasses <-
        Gen.element [upTo . (`div` 4), upTo, \n -> (n -) <$> upTo (n `div` 4)]
    graded <- traverse (const (genGraded genPasses)) roles
    broken <- upTo (sum (Map.map trials graded) `div` 10)
    hit <- take (fromIntegral broken) <$> Gen.shuffle (Map.keys roles)
    sequenceA
        (Map.intersectionWith genResult roles (foldr (Map.adjust breakOne) graded hit))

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

genResult :: Maybe AgentRole -> CaseCounts -> Gen CaseResult
genResult role counts = case role of
    Nothing -> pure (FirstCall counts)
    Just named -> Pair named <$> turns <*> turns <*> pure counts
  where
    -- A passed trial did both; any other may have done one of the two, or broken there.
    turns = do
        lucky <- upTo rest
        misses <- upTo (rest - lucky)
        pure Tally {hits = counts.pass + lucky, misses}
    rest = counts.fail + counts.error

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

hash :: Gen Text
hash =
    Text.pack
        <$> Gen.list (Range.singleton 40) (Gen.element (['0' .. '9'] <> ['a' .. 'f']))

upTo :: Natural -> Gen Natural
upTo most = Gen.integral (Range.linear 0 most)
