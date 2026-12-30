-- | Runs of the review eval built by hand, and what a review in one found.
module Processes.Evals.Testlib.Reviews (
    reviewMeta,
    runOn,
    retryCase,
    pairOf,
    tenPairs,
    tried,
    found,
    quiet,
    stopped,
    cutShort,
    bugFinding,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (fromGregorian)
import Engine.Run.Stored.Span (ModelId (..))
import Facts.Review.Api (Severity (..))
import Facts.Review.Testlib.Fixtures (path)
import Processes.Evals.Api
import Shared.Stored.StepArtifact (Sha (..), knownNonBlank)
import Shared.Stored.Words (tshow)

reviewMeta :: ReviewMeta
reviewMeta =
    ReviewMeta
        { madeFrom =
            Meta
                { mainCommit = Sha (Text.replicate 40 "a")
                , casesTree = TreeId (Text.replicate 40 "d")
                }
        , session = Session (ModelId "deepseek-flash") (ClientVersion "1.2.3")
        }

-- | The run counted from these pairs.
runOn :: NonEmpty ReviewedPair -> Run
runOn = reviewRun (SuiteName "reviewer") reviewMeta

-- | A pair whose bug is a retry.
retryCase :: ReviewCase
retryCase =
    ReviewCase
        { files = path "src/a.sh" :| []
        , words = knownNonBlank "retry" :| []
        , hit = knownNonBlank "The retry never ends."
        , offTopic = knownNonBlank "A name is unclear."
        }

-- | The pair of 'retryCase' under this name, with these trials of its bug and of its twin.
pairOf ::
    Text -> Map TrialName TrialResult -> Map TrialName TrialResult -> ReviewedPair
pairOf name bug twin =
    ReviewedPair
        { caseId = CaseId name
        , answer = retryCase
        , results = Sides {bug, twin}
        }

-- | A full run: ten pairs of one kind, named p0 to p9.
tenPairs :: [ReviewTrial] -> [ReviewTrial] -> NonEmpty ReviewedPair
tenPairs bug twin =
    NonEmpty.map
        (\n -> pairOf ("p" <> tshow n) (tried bug) (tried twin))
        (0 :| [1 .. 9 :: Int])

-- | A side's trials under the names 1, 2 and so on, each on 2026-12-29 at a cost of one cent.
tried :: [ReviewTrial] -> Map TrialName TrialResult
tried trials' =
    Map.fromList
        [ (TrialName (tshow n), TrialResult {trial, use})
        | (n, trial) <- zip [1 :: Int ..] trials'
        ]
  where
    use =
        TrialUse
            { day = fromGregorian 2026 12 29
            , tokens = Tokens {input = 10, cacheRead = 7, cacheWrite = 2, output = 5}
            , cost = 0.01
            , lookedAt = []
            }

found, quiet, stopped :: ReviewTrial
found = Finished [bugFinding]
quiet = Finished []
stopped = Unfinished NoReviewBegan

-- | A review that ended too early, with what it had found by then.
cutShort :: [ReviewFinding] -> ReviewTrial
cutShort =
    Unfinished
        . FellShort (ReviewShortfall {kind = "not_terminal", reviewer = Nothing} :| [])

-- | A posted Major that names the pair's bug.
bugFinding :: ReviewFinding
bugFinding =
    ReviewFinding
        { path = path "src/a.sh"
        , title = "The retry never ends"
        , why = "Seen in the diff."
        , severity = Right Major
        , placement = Right Inline
        }
