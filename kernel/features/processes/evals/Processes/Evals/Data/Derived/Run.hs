{- | What one eval run counted, and what it was measured on. A baseline is a run
too. It is under @Data/Derived@ though a baseline is a file on main:
@Data/Stored@ holds the types of the event log, and no event holds a run.
-}
module Processes.Evals.Data.Derived.Run (
    Run (..),
    Runs (..),
    SuiteName (..),
    ClientVersion (..),
    parseClientVersion,
    TreeId (..),
    GraderVersion (..),
    CaseId (..),
    CaseCounts (..),
    trials,
    passes,
    Tally (..),
    asked,
    Tokens (..),
    cacheOverInput,
) where

import Data.Char (isSpace)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Span (ModelId)
import Numeric.Natural (Natural)
import Shared.Stored.MergedTree (TreeId (..))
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
    -- ^ Git's id of the folder of cases.
    , graderVersion :: GraderVersion
    , cases :: Map CaseId CaseCounts
    , tokens :: Tokens
    }
    deriving stock (Eq, Show)

-- | A suite, by the name of its folder of cases.
newtype SuiteName = SuiteName Text
    deriving stock (Eq, Show)

-- | The version of the client that ran the agents.
newtype ClientVersion = ClientVersion Text
    deriving stock (Eq, Show)

-- | Refuses a blank one: it would leave a hole in the report's line.
parseClientVersion :: Text -> Maybe ClientVersion
parseClientVersion raw
    | Text.all isSpace raw = Nothing
    | otherwise = Just (ClientVersion raw)

-- | Raised by hand when the same transcript, or the same case, would now count differently.
newtype GraderVersion = GraderVersion Natural
    deriving stock (Eq, Show)

newtype CaseId = CaseId Text
    deriving stock (Eq, Ord, Show)

-- | A case's trials by how they ended. An error is a trial that broke, so it says nothing of the agent.
data CaseCounts = CaseCounts {pass :: Natural, fail :: Natural, error :: Natural}
    deriving stock (Eq, Show)

instance Semigroup CaseCounts where
    a <> b =
        CaseCounts
            { pass = a.pass + b.pass
            , fail = a.fail + b.fail
            , error = a.error + b.error
            }

instance Monoid CaseCounts where
    mempty = CaseCounts {pass = 0, fail = 0, error = 0}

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

-- | Whether it breaks that rule, so @input@ was counted without its cache.
cacheOverInput :: Tokens -> Bool
cacheOverInput tokens = tokens.cacheRead + tokens.cacheWrite > tokens.input

instance Semigroup Tokens where
    a <> b =
        Tokens
            { input = a.input + b.input
            , cacheRead = a.cacheRead + b.cacheRead
            , cacheWrite = a.cacheWrite + b.cacheWrite
            , output = a.output + b.output
            }

instance Monoid Tokens where
    mempty = Tokens {input = 0, cacheRead = 0, cacheWrite = 0, output = 0}
