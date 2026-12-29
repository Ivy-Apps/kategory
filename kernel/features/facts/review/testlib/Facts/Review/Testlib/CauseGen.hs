-- | Generators of a finding's cause: its id, owner and lane.
module Facts.Review.Testlib.CauseGen (
    genListing,
    causeId,
    genCauseId,
    genOwner,
    genLaneSlot,
) where

import Data.Maybe (fromMaybe)
import Data.Text qualified as Text
import Facts.Review.Data.Stored.Cause qualified as Cause (
    CauseId,
    LaneSlot (..),
    Listing (..),
    Owner (..),
    parseCauseId,
 )
import Facts.Review.Testlib.ShardGen (genShardRef)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Testlib.TextGen (genNonBlank)

genListing :: Gen Cause.Listing
genListing =
    Cause.Listing
        <$> Gen.list (Range.linear 0 3) genNonBlank
        <*> Gen.integral (Range.linear 0 2)

-- | @C<n>@, n from 1 ('Cause.parseCauseId').
causeId :: Natural -> Cause.CauseId
causeId n =
    fromMaybe
        (error "C<n> from 1 is an id")
        (Cause.parseCauseId ("C" <> Text.pack (show n)))

genCauseId :: Gen Cause.CauseId
genCauseId = causeId <$> Gen.integral (Range.linear 1 6)

-- | A cause's owner: a lane's slot, or settled for a reason.
genOwner :: Gen Cause.Owner
genOwner = Gen.choice [Cause.OwnedBy <$> genLaneSlot, Cause.Settled <$> genNonBlank]

-- | A lane's reviewer on the whole diff or a planned shard.
genLaneSlot :: Gen Cause.LaneSlot
genLaneSlot = Cause.LaneSlot <$> Gen.enumBounded <*> genShardRef
