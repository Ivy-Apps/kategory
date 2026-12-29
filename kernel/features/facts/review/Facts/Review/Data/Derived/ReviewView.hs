{-# LANGUAGE DerivingVia #-}

{- | What the posted review shows of a run, computed from its log and the
store's span totals.
-}
module Facts.Review.Data.Derived.ReviewView (
    ReviewView (..),
    RunFacts (..),
    Spender (..),
    Spent (..),
    Tokens (..),
    Hunks,
    Skip (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Time (NominalDiffTime)
import Engine.Run.Stored.Concern (Concern)
import Facts.Review.Data.Derived.Verification (GroupStanding)
import Facts.Review.Data.Stored.Finding (
    Coverage,
    Decision,
    Discard,
    Finding,
    FindingId,
    Round,
    Shortfall,
 )
import Facts.Review.Data.Stored.Reviewer (ReviewerId)
import Facts.Review.Data.Stored.Source (Filter, Hunk, TestMarks)
import Facts.Review.Data.Stored.Verification (Verification)
import GHC.Generics (Generic, Generically (..))
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (Path)
import Shared.Stored.FlowName (ReviewedFlow)
import Shared.Stored.Fuel (Fuel)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (Judgement, NonBlank, Sha, Url)

{- | What the posted review shows, and nothing more: the run's facts, the
lead's assessment and the findings of this round and earlier ones, each
with the lead's decision. The counts the summary shows derive from these.
-}
data ReviewView = ReviewView
    { flow :: ReviewedFlow
    -- ^ The review's flow, which decides how each kept finding is treated ('Facts.Review.View.Render.keptFinding').
    , round :: Round
    , pr :: Url
    -- ^ The PR under review, whose diff the summary's bullets link into.
    , headSha :: Maybe Sha
    -- ^ The commit the review read, as gather logged it: none before gather, or in a log an older kernel wrote.
    , fuel :: Fuel
    , ran :: RunFacts
    , assessment :: Maybe NonBlank
    -- ^ None when the lead handed back without one.
    , findings :: [(Finding FindingId, Decision)]
    , discardedConcerns :: [(Concern, Discard)]
    -- ^ The reviewers' concerns the lead discarded, each with its reason.
    , requirements :: Map RequirementId (Judgement, Maybe NonBlank)
    -- ^ Each requirement's verdict, and the reviewers' reason for it when they gave one.
    , checked :: Map ReviewerId (Set Path)
    -- ^ The diff's files each aspect's reviewers read: none read for context alone.
    , uncovered :: Map ReviewerId (Set Path)
    -- ^ The files each aspect's reviewers were assigned and left unread: no aspect with none.
    , toCover :: Set Path
    -- ^ The diff's files the review's coverage counts, as 'filesRead' does.
    , skipped :: [(Path, Skip)]
    -- ^ The files out of the plan no reviewer read, and why each is.
    , filesRead :: Coverage
    -- ^ How many of the diff's files to review the reviewers read.
    , shortfalls :: [Shortfall]
    -- ^ Each way the run, as logged, falls short of the data a verdict needs; 'Facts.Review.View.Render.shortfallsOf' adds the findings' own.
    , verifications :: Map FindingId Verification
    -- ^ The latest verifier's verdict on each finding: none for one not checked yet.
    , standings :: Map FindingId GroupStanding
    -- ^ The standing of the verifier group each grouped finding sits in.
    , testMarks :: Map Path TestMarks
    -- ^ What marks each diff file's test code, by its path: whether a finding's location is test code ('Facts.Review.Logic.TestCode.codeIn').
    }
    deriving stock (Eq, Show)

{- | How the run went, from its log and the store's span totals: what each
spender that spawned spent, and the time from its first event to its last.
The lead's own tokens are not counted.
-}
data RunFacts = RunFacts
    { spent :: Map Spender Spent
    , wallTime :: NominalDiffTime
    }
    deriving stock (Eq, Show)

-- | Who the run spawned and whose tokens the footer shows, in the order it shows them.
data Spender = Reviewers | Skeptic | Verifiers
    deriving stock (Eq, Ord, Show)

{- | One spender's spawns, retries too, each with the name of the model it
asked for, none when it named none (free text a model wrote, so posted
escaped); and its tokens, from the store's totals of its spans with both
counts known: none when no span has them.
-}
data Spent = Spent {models :: NonEmpty (Maybe NonBlank), tokens :: Maybe Tokens}
    deriving stock (Eq, Generic, Show)
    deriving (Semigroup) via Generically Spent

{- | Tokens summed over spans: @input@ includes the cached ones, as
OpenTelemetry's @gen_ai.usage.input_tokens@ does; @cached@ is the part of
it read from a cache (@gen_ai.usage.cache_read.input_tokens@), none unless
every span summed reported it; @output@ includes any reasoning.
-}
data Tokens = Tokens {input :: Natural, cached :: Maybe Natural, output :: Natural}
    deriving stock (Eq, Show)

instance Semigroup Tokens where
    a <> b =
        Tokens
            { input = a.input + b.input
            , cached = (+) <$> a.cached <*> b.cached
            , output = a.output + b.output
            }

-- | The diff's hunks by file. A file with none, or not in the map, anchors no comment.
type Hunks = Map Path [Hunk]

-- | Why a file is out of the plan: a filter marked it, or the lead deferred it for a reason.
data Skip = Filtered Filter | Deferred NonBlank
    deriving stock (Eq, Show)
