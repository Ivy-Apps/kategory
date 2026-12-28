{- | What one eval run counted, and what it was measured on. A baseline is a run
too. It is under @Data/Derived@ though a baseline is a file on main:
@Data/Stored@ holds the types of the event log, and no event holds a run.
-}
module Processes.Evals.Data.Derived.Run (
    Run (..),
    Runs (..),
    SuiteName (..),
    ClientVersion (..),
    TreeId (..),
    GraderVersion (..),
    CaseId (..),
    CaseResult (..),
    countsOf,
    CaseCounts (..),
    trials,
    passes,
    Tally (..),
    asked,
    Tokens (..),
) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Engine.Graph.Flow (AgentRole)
import Engine.Run.Stored.Span (ModelId)
import Numeric.Natural (Natural)
import Shared.Stored.StepArtifact (Sha)

-- | The run to judge, the baseline on main and, once asked for, the run of the branch's start.
data Runs = Runs {now :: Run, baseline :: Maybe Run, start :: Maybe Run}
    deriving stock (Eq, Show)

data Run = Run
    { suite :: SuiteName
    , mainCommit :: Sha
    , model :: ModelId
    , client :: ClientVersion
    , casesTree :: TreeId
    , graderVersion :: GraderVersion
    , cases :: Map CaseId CaseResult
    , tokens :: Tokens
    }
    deriving stock (Eq, Show)

-- | A suite, by the name of its folder of cases.
newtype SuiteName = SuiteName Text
    deriving stock (Eq, Show)

-- | The version of the client that ran the agents.
newtype ClientVersion = ClientVersion Text
    deriving stock (Eq, Show)

-- | Git's id of the folder of cases: a tree, so no 'Sha', which is a commit.
newtype TreeId = TreeId Text
    deriving stock (Eq, Show)

-- | Raised by hand when the same transcript, or the same case, would now count differently.
newtype GraderVersion = GraderVersion Natural
    deriving stock (Eq, Show)

newtype CaseId = CaseId Text
    deriving stock (Eq, Ord, Show)

data CaseResult
    = FirstCall CaseCounts
    | {- | A bug and its fixed twin, judged by one role: the bugs it found, the
      twins it stayed quiet on, and the trials that did both. Each tally has its
      own count of turns, as one turn of a trial can break while the other ends.
      -}
      Pair AgentRole Tally Tally CaseCounts
    deriving stock (Eq, Show)

countsOf :: CaseResult -> CaseCounts
countsOf = \case
    FirstCall counts -> counts
    Pair _ _ _ counts -> counts

-- | A case's trials by how they ended. An error is a trial that broke, so it says nothing of the agent.
data CaseCounts = CaseCounts {pass :: Natural, fail :: Natural, error :: Natural}
    deriving stock (Eq, Show)

trials :: CaseCounts -> Natural
trials counts = counts.pass + counts.fail + counts.error

-- | The passes among the graded trials.
passes :: CaseCounts -> Tally
passes counts = Tally {hits = counts.pass, misses = counts.fail}

-- | An "n of m": n hits, m hits and misses.
data Tally = Tally {hits :: Natural, misses :: Natural}
    deriving stock (Eq, Show)

instance Semigroup Tally where
    a <> b = Tally {hits = a.hits + b.hits, misses = a.misses + b.misses}

instance Monoid Tally where
    mempty = Tally {hits = 0, misses = 0}

-- | The m of an "n of m".
asked :: Tally -> Natural
asked tally = tally.hits + tally.misses

-- | The tokens a run used. @input@ already holds both cache counts.
data Tokens = Tokens
    { input :: Natural
    , cacheRead :: Natural
    , cacheWrite :: Natural
    , output :: Natural
    }
    deriving stock (Eq, Show)
