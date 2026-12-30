-- | Runs of the review eval built by hand, and what a review in one found.
module Processes.Evals.Testlib.Reviews (
    reviewMeta,
    pairOf,
    tenPairs,
    tried,
    found,
    quiet,
    stopped,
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
        , date = fromGregorian 2026 12 29
        }

-- | A pair of this name, whose bug is a retry, with these trials of its bug and of its twin.
pairOf :: Text -> Map Text TrialResult -> Map Text TrialResult -> ReviewedPair
pairOf name bug twin =
    ReviewedPair
        { caseId = CaseId name
        , answer =
            ReviewCase
                { files = path "src/a.sh" :| []
                , words = knownNonBlank "retry" :| []
                , hit = knownNonBlank "The retry never ends."
                , offTopic = knownNonBlank "A name is unclear."
                }
        , results = Sides {bug, twin}
        }

-- | A full run: ten pairs of one kind, named p0 to p9.
tenPairs :: [ReviewTrial] -> [ReviewTrial] -> NonEmpty ReviewedPair
tenPairs bug twin =
    NonEmpty.map
        (\n -> pairOf ("p" <> tshow n) (tried bug) (tried twin))
        (0 :| [1 .. 9 :: Int])

-- | A side's trials under the names 1, 2 and so on, each at a cost of one cent.
tried :: [ReviewTrial] -> Map Text TrialResult
tried trials' =
    Map.fromList
        [(tshow n, TrialResult {trial, use}) | (n, trial) <- zip [1 :: Int ..] trials']
  where
    use =
        TrialUse
            { tokens = Tokens {input = 10, cacheRead = 7, cacheWrite = 2, output = 5}
            , cost = 0.01
            , wentLooking = False
            }

found, quiet, stopped :: ReviewTrial
found = Finished [bugFinding]
quiet = Finished []
stopped = Unfinished NoReviewBegan

-- | A posted Major that names the pair's bug.
bugFinding :: ReviewFinding
bugFinding =
    ReviewFinding
        { path = path "src/a.sh"
        , title = "The retry never ends"
        , why = Just "Seen in the diff."
        , severity = Right Major
        , placement = Right Inline
        }
