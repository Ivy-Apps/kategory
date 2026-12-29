-- | An eval run, counted from its trials.
module Processes.Evals.Logic.Counted (
    countRun,
    countGrades,
    Meta (..),
    Trial (..),
    Uncounted (..),
) where

import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Numeric.Natural (Natural)
import Processes.Evals.Data.Derived.Case (Case)
import Processes.Evals.Data.Derived.Run (
    CaseCounts (..),
    CaseId,
    Run (..),
    SuiteName,
    TreeId,
 )
import Processes.Evals.Data.Derived.Transcript (Session (..), Transcript (..))
import Processes.Evals.Logic.Grade (Grade (..), grade, graderVersion)
import Shared.Stored.StepArtifact (Sha)

-- | What a run was made from, as its runner noted it.
data Meta = Meta {mainCommit :: Sha, casesTree :: TreeId}
    deriving stock (Eq, Show)

data Trial
    = -- | The service failed it, so it left no turn.
      Broke
    | -- | Its turn, and the case with the ids of this trial in it.
      Graded Case Transcript
    deriving stock (Eq, Show)

-- | Why trials make no run.
data Uncounted
    = Untried CaseId
    | -- | Every trial broke, and how many there are.
      AllBroke Natural
    | -- | No turn says what it ran on.
      NoSession
    | -- | Two turns that ran on another model or client.
      TwoSessions Session Session
    deriving stock (Eq, Show)

-- | The run of these cases. Each case is there once.
countRun ::
    SuiteName -> Meta -> NonEmpty (CaseId, [Trial]) -> Either Uncounted Run
countRun suite meta tried = do
    traverse_ (Left . Untried) [case' | (case', []) <- toList tried]
    session <- sessionOf trials
    pure
        Run
            { suite
            , mainCommit = meta.mainCommit
            , model = session.model
            , client = session.client
            , casesTree = meta.casesTree
            , graderVersion
            , cases = Map.fromList . toList $ fmap (countGrades . map gradeTrial) <$> tried
            , tokens = foldMap (.tokens) (turnsOf trials)
            }
  where
    trials = foldMap snd tried

-- | The one model and client that all turns ran on. A turn that names none says nothing against it.
sessionOf :: [Trial] -> Either Uncounted Session
sessionOf trials = case (turns, mapMaybe (.session) turns) of
    ([], _) -> Left . AllBroke . fromIntegral . length $ trials
    (_, []) -> Left NoSession
    (_, one : others) ->
        one <$ traverse_ (Left . TwoSessions one) (filter (/= one) others)
  where
    turns = turnsOf trials

turnsOf :: [Trial] -> [Transcript]
turnsOf trials = [turn | Graded _ turn <- trials]

gradeTrial :: Trial -> Maybe Grade
gradeTrial = \case
    Broke -> Nothing
    Graded case' turn -> Just (grade case' turn)

-- | A case's trials by their grades. One with none is an error.
countGrades :: [Maybe Grade] -> CaseCounts
countGrades = foldl' add CaseCounts {pass = 0, fail = 0, error = 0}
  where
    add counts = \case
        Nothing -> counts {error = counts.error + 1}
        Just Passed -> counts {pass = counts.pass + 1}
        Just Failed -> counts {fail = counts.fail + 1}
