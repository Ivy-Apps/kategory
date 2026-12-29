-- | What settling a review reviewer's attempt reads, and how it settles.
module Processes.Handbacks.Data.Derived.Attempt (
    AttemptCtx (..),
    Cover (..),
    Continuing (..),
    Settled (..),
    Checked (..),
    ReadAhead (..),
) where

import Data.Set (Set)
import Data.Text (Text)
import Engine.Run.Stored.Concern (Concern)
import Engine.Run.Stored.Span (TokenWord)
import Facts.Review.Api (
    FindingId,
    Hunks,
    Sections,
    Slot,
    Verification,
    VerifyRefusal,
 )
import Facts.Review.Api qualified as DiffLines
import Facts.Review.Api qualified as Log
import Facts.Review.Api qualified as Verification
import Run.Event (Event)
import Shared.Stored.FilePath (Path)
import Shared.Stored.Id (AgentId, SpanId)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (NonBlank, RunFlow)

-- | What settling an attempt of a slot reads besides its hand-back.
data AttemptCtx = AttemptCtx
    { slot :: Slot
    , flow :: RunFlow
    -- ^ The run's flow, which decides whether a finding outside the diff is dropped ('Log.outsideDiff').
    , hunks :: Maybe Hunks
    {- ^ The diff's hunks, once gathered ('Log.gatheredHunks'). Their files say
    whether a path keeps or loses git's @a/@ @b/@ prefix.
    -}
    , listed :: Set RequirementId
    -- ^ The requirements the slot judges: a group's, none for a lane.
    , freshIds :: [FindingId]
    -- ^ The ids its findings take, in their local @F<k>@ order ('Log.freshFindingIds').
    , handover :: Log.Remaining
    -- ^ The files its attempts left to read, before this one ('Log.remaining').
    , by :: Maybe SpanId
    -- ^ The span of the worker whose hand-back this is: none for one piped in by hand.
    , sections :: Sections
    -- ^ The diff file's sections the hand-back's lines may count ('Facts.Review.Logic.DiffLines.sourcePlace'): none when not read.
    }
    deriving stock (Eq, Show)

{- | Who reads the files a reviewer's worker handed over unread: none, at
a level that leaves them unread ('Shared.Stored.Fuel.unreadFiles'); a fresh successor; or
that worker's agent, resumed with its context kept.
-}
data Cover = LeaveUnread | Successor (Set Path) | Resume AgentId (Set Path)
    deriving stock (Eq, Show)

-- | Whether the harness gives the lead a tool that continues an agent which handed back.
data Continuing = CanContinue | CannotContinue
    deriving stock (Eq, Show)

{- | How an attempt settles: its hand-back taken, with the events its block
adds, in order, the token its end records and what of it the kernel did not
read; or refused with the reason its retry reads, adding nothing.
-}
data Settled = Accepted [Event] TokenWord (Maybe Concern) | Refused NonBlank
    deriving stock (Eq, Show)

{- | A verifier's verdicts as the shell checked them before the lock: each
by its finding, passed or refused; or none, as the reviewed head did not
fetch, for this reason.
-}
data Checked
    = Checked [(FindingId, Either VerifyRefusal Verification)]
    | Unread Text
    deriving stock (Eq, Show)

-- | What a hand-back needs read before the lock, by the node its worker ran on.
data ReadAhead
    = NoneAhead
    | VerdictsAhead Verification.VerifierGroup Checked
    | SectionsAhead DiffLines.Sections
