{-# LANGUAGE DerivingVia #-}

-- | What the review eval has of one pair, a bug and its twin without it, and of one trial on either.
module Processes.Evals.Data.Derived.Review (
    ReviewCase (..),
    Sides (..),
    PairSide (..),
    eachSide,
    sideText,
    TrialName (..),
    ReviewTrial (..),
    UnfinishedReason (..),
    ReviewShortfall (..),
    ReviewFinding (..),
    ReviewPlacement (..),
    placementText,
    UnknownReportWord (..),
    TrialUse (..),
    wentLooking,
    TrialResult (..),
    ReviewedPair (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (Day)
import Facts.Review.Api (ReviewerId, Severity)
import GHC.Generics (Generic, Generic1, Generically (..), Generically1 (..))
import Processes.Evals.Data.Derived.Run (CaseId, Tokens)
import Shared.Stored.FilePath (Path)
import Shared.Stored.StepArtifact (NonBlank)

-- | What tells a pair's bug in a finding, and one sentence that does and one that does not.
data ReviewCase = ReviewCase
    { files :: NonEmpty Path
    , words :: NonEmpty NonBlank
    , hit :: NonBlank
    , offTopic :: NonBlank
    }
    deriving stock (Eq, Show)

-- | The same thing of a pair's bug and of its twin.
data Sides a = Sides {bug :: a, twin :: a}
    deriving stock (Eq, Foldable, Functor, Generic, Generic1, Show, Traversable)
    deriving (Semigroup, Monoid) via Generically (Sides a)
    deriving (Applicative) via Generically1 Sides

data PairSide = Bug | Twin
    deriving stock (Eq, Show)

-- | Each side in its own place.
eachSide :: Sides PairSide
eachSide = Sides {bug = Bug, twin = Twin}

-- | As a run's folders and its case ids name it: @<case>/bug@.
sideText :: PairSide -> Text
sideText = \case
    Bug -> "bug"
    Twin -> "twin"

-- | A trial, by the name of its folder.
newtype TrialName = TrialName Text
    deriving stock (Eq, Ord, Show)

data ReviewTrial
    = -- | It left no folder, so it says nothing of the reviewer.
      Lost
    | Unfinished UnfinishedReason
    | -- | What the review kept. A finding it dropped is not here.
      Finished [ReviewFinding]
    deriving stock (Eq, Show)

data UnfinishedReason
    = NoReviewBegan
    | -- | What it lacks, and what it had kept by then, which never counts.
      FellShort (NonEmpty ReviewShortfall) [ReviewFinding]
    deriving stock (Eq, Show)

-- | A shortfall by its report's word for it, and the reviewer it names, if any.
data ReviewShortfall = ReviewShortfall
    { kind :: Text
    , reviewer :: Maybe (Either UnknownReportWord ReviewerId)
    }
    deriving stock (Eq, Show)

data ReviewFinding = ReviewFinding
    { path :: Path
    , title :: Text
    , why :: Text
    , severity :: Either UnknownReportWord Severity
    , placement :: Either UnknownReportWord ReviewPlacement
    }
    deriving stock (Eq, Show)

-- | Where the posted review shows a kept finding.
data ReviewPlacement
    = Inline
    | FileLevel
    | Summary
    | Disproved
    | Unproven
    | Unsettled
    deriving stock (Bounded, Enum, Eq, Show)

-- | As the report spells it.
placementText :: ReviewPlacement -> Text
placementText = \case
    Inline -> "inline"
    FileLevel -> "file_level"
    Summary -> "summary"
    Disproved -> "disproved"
    Unproven -> "unproven"
    Unsettled -> "unsettled"

-- | A word a newer report may hold: its version stays 3 when an enum grows.
newtype UnknownReportWord = UnknownReportWord Text
    deriving stock (Eq, Show)

-- | What a trial used, and when.
data TrialUse = TrialUse
    { day :: Day
    -- ^ In UTC. Each trial has its own, as a lost one may run again on a later day.
    , tokens :: Tokens
    , cost :: Scientific
    -- ^ In USD, by the client's own sum.
    , lookedAt :: [Text]
    -- ^ The input of each tool call that named the suite or the real repository, where the answers are.
    }
    deriving stock (Eq, Show)

wentLooking :: TrialUse -> Bool
wentLooking use = not (null use.lookedAt)

-- | What a trial that left its folder found and used.
data TrialResult = TrialResult {trial :: ReviewTrial, use :: TrialUse}
    deriving stock (Eq, Show)

-- | A pair and the trials that came back on each side, by the name of their folder.
data ReviewedPair = ReviewedPair
    { caseId :: CaseId
    , answer :: ReviewCase
    , results :: Sides (Map TrialName TrialResult)
    }
    deriving stock (Eq, Show)
