-- | Eval runs built by hand, all on the same suite, grader and model.
module Processes.Evals.Testlib.Fixtures (ofCases, firstCalls, ofSix) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Engine.Run.Stored.Span (ModelId (..))
import Numeric.Natural (Natural)
import Processes.Evals.Api (
    CaseCounts (..),
    CaseId (..),
    CaseResult (..),
    ClientVersion (..),
    GraderVersion (..),
    Run (..),
    SuiteName (..),
    Tokens (..),
    TreeId (..),
 )
import Shared.Show (tshow)
import Shared.Stored.StepArtifact (Sha (..))

-- | 'firstCalls' under the names 1, 2 and so on.
ofSix :: [Natural] -> Run
ofSix = firstCalls . zip (map tshow [1 :: Int ..])

-- | First calls with these passes of six graded trials.
firstCalls :: [(Text, Natural)] -> Run
firstCalls passed =
    ofCases
        [ (name, FirstCall CaseCounts {pass, fail = 6 - pass, error = 0})
        | (name, pass) <- passed
        ]

ofCases :: [(Text, CaseResult)] -> Run
ofCases results =
    Run
        { suite = SuiteName "first"
        , mainCommit = Sha "9a8b7c6d5e4f"
        , model = ModelId "claude-haiku-5-5"
        , client = ClientVersion "2.1.357"
        , casesTree = TreeId "5d6e7f8"
        , graderVersion = GraderVersion 1
        , cases = Map.fromList [(CaseId name, result) | (name, result) <- results]
        , tokens = Tokens {input = 0, cacheRead = 0, cacheWrite = 0, output = 0}
        }
