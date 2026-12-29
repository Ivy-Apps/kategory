{- | A review as its run's log holds it: the sources gathered, the shards
the diff is split into, the files each reviewer read, the findings raised
and the lead's latest decision on each. "Facts.Review.Logic.Log" folds it.
-}
module Facts.Review.Data.Derived.ReviewLog (
    ReviewLog (..),
    LoggedConcern (..),
    ConcernState (..),
    Logged (..),
    Triage (..),
    OrderedShard (..),
    Remaining (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Engine.Run.Stored.Concern (Concern)
import Facts.Review.Data.Stored.Cause (CauseId, Listing, Owner)
import Facts.Review.Data.Stored.Finding (
    ConcernId,
    Decision,
    Discard,
    Finding,
    FindingId,
 )
import Facts.Review.Data.Stored.Raise (RaisedIn)
import Facts.Review.Data.Stored.Shard (Shard, ShardScope)
import Facts.Review.Data.Stored.Slot (ShardRef, Slot)
import Facts.Review.Data.Stored.Source (Source, SourceKind, SourceOrigin)
import Facts.Review.Data.Stored.Verification (Verification)
import Shared.Stored.FilePath (Path)
import Shared.Stored.Id (ShardId)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (Judgement, NonBlank)

-- | A review run's log of its review: empty before its first review event.
data ReviewLog = ReviewLog
    { sources :: Map SourceKind (SourceOrigin, Source)
    -- ^ Each kind gathered once a round: only 'Facts.Review.Logic.Log.gathered' writes it, so a key matches its source's kind.
    , plan :: Map ShardId Shard
    -- ^ The shards the lead split the diff into: none when it reviews the diff whole.
    , deferred :: Map Path NonBlank
    -- ^ The paths whose files of the diff the lead left out of the plan, and why ('Facts.Review.Logic.Log.skip').
    , coverage :: Map Slot (Set Path)
    -- ^ The files each reviewer read in each shard it reviewed.
    , rejected :: Map Slot NonBlank
    -- ^ Why the kernel rejected each slot's latest hand-back: none once a later one is taken ('Facts.Review.Logic.Log.handedBack').
    , found :: Map FindingId Logged
    , verifications :: Map FindingId Verification
    -- ^ The latest verifier's verdict on each finding 'found' holds ('Facts.Review.Logic.Log.verified').
    , concerns :: Map ConcernId LoggedConcern
    -- ^ What reviewers' hand-backs said that the kernel did not read: apart from 'found', as a concern has no place nor severity.
    , judged :: Map RequirementId (Judgement, NonBlank)
    -- ^ The latest reviewer's judgement of each requirement, and its reason.
    , causes :: Listing
    -- ^ The causes the risk's skeptics listed: none in a log older than causes.
    , owners :: Map CauseId Owner
    -- ^ The latest owner the lead gave each listed cause ('Facts.Review.Logic.Log.causeOwned').
    }
    deriving stock (Eq, Show)

-- | A reviewer's concern as its hand-back left it, in the slot it came from, and how the lead settled it.
data LoggedConcern = LoggedConcern {slot :: Slot, concern :: Concern, settling :: ConcernState}
    deriving stock (Eq, Show)

{- | Where the lead stands on a concern: not settled yet, settled by the
findings it raised from it, or discarded for a reason, as a new finding is.
-}
data ConcernState = Open | RaisedAs (NonEmpty FindingId) | DroppedFor Discard
    deriving stock (Eq, Show)

-- | A finding as raised, where it was raised, and the lead's call on it.
data Logged = Logged {finding :: Finding FindingId, place :: RaisedIn, triage :: Triage}
    deriving stock (Eq, Show)

-- | The latest call on a finding, the lead's or the kernel's drop ('Facts.Review.Logic.Log.outsideDiff'): a re-triage replaces it.
data Triage = Untriaged | Triaged Decision
    deriving stock (Eq, Show)

-- | A shard as 'Facts.Review.Logic.Log.shardOrder' lists it: its slot reference and scope.
data OrderedShard = OrderedShard
    { ref :: ShardRef
    , shardScope :: ShardScope
    }
    deriving stock (Eq, Show)

{- | Whether a slot's next attempt is told the files left to read: a locked
lane's slot on a planned shard reads every file assigned it, so a successor
takes what its attempts left ('Facts.Review.Logic.Log.remaining'). A requirement group's slot and a
lane reading the whole diff never hand over: they read what their calls
allow, and their coverage is taken as they claim it.
-}
data Remaining = NeverHandsOver | Remaining (Set Path)
    deriving stock (Eq, Show)
