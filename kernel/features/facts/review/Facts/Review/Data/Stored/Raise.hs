-- | Where a finding was raised, and who raised it.
module Facts.Review.Data.Stored.Raise (
    Raise (..),
    RaisedIn (..),
    raisedConcern,
) where

import Facts.Review.Data.Stored.Finding (
    ConcernId (..),
    FindingId (..),
    FindingNo,
    Round,
 )
import Facts.Review.Data.Stored.Slot (ShardRef)
import Shared.Stored.Id (SpanId)

{- | Where a finding was raised: in a shard this round, or by an earlier
round, the latest that posted it, as gather reads it back from the PR.
This round's names the span of the reviewer's worker that raised it, as
the writer knew it: none for one the lead raised from a concern, a
hand-back piped in by hand or an older log. An earlier round's names no
span of this run.
-}
data RaisedIn = ThisRound ShardRef (Maybe SpanId) | PostedIn Round
    deriving stock (Eq, Show)

{- | Who raised a finding: a reviewer or an earlier round, where it says
('RaisedIn'); or the lead, from the concern of this number that the
finding's own reviewer left in its round. That concern's slot is its place,
so no raise can name a place or a concern that contradicts the other.
-}
data Raise = At RaisedIn | FromConcern FindingNo
    deriving stock (Eq, Show)

-- | The concern a raise 'FromConcern' this number names, of the finding's round and reviewer.
raisedConcern :: FindingId -> FindingNo -> ConcernId
raisedConcern fid = ConcernId fid.round fid.reviewer
