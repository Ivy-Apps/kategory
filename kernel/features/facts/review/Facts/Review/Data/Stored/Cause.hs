-- | The causes the skeptics listed, and who answers for each.
module Facts.Review.Data.Stored.Cause (
    CauseId,
    causeIds,
    causeIdText,
    parseCauseId,
    Listing (..),
    noListing,
    Owner (..),
    LaneSlot (..),
    laneSlot,
    laneSlotOf,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Stored.Reviewer (Lane, ReviewerId (..))
import Facts.Review.Data.Stored.Slot (ShardRef, Slot (..))
import Numeric.Natural (Natural)
import Shared.Stored.StepArtifact (NonBlank)
import Shared.Stored.Words (parsePositive, tshow)

{- | @C<n>@, n from 1: a listing's ids are C1..Cm in order ('causeIds'); one
parsed from a command may name none of them.
-}
newtype CauseId = CauseId Natural
    deriving stock (Eq, Ord, Show)

-- | C1, C2 and on, without end.
causeIds :: [CauseId]
causeIds = map CauseId [1 ..]

causeIdText :: CauseId -> Text
causeIdText (CauseId n) = "C" <> tshow n

-- | One spelling per id: 'causeIdText''s.
parseCauseId :: Text -> Maybe CauseId
parseCauseId raw = CauseId <$> (Text.stripPrefix "C" raw >>= parsePositive)

{- | What the skeptics' hand-backs listed, in the order they handed back:
each cause's title, and how many hand-backs listed none, as a skeptic that
skips the @C<n>@ format writes.
-}
data Listing = Listing {titles :: [NonBlank], silent :: Natural}
    deriving stock (Eq, Show)

-- | The listing of a review whose skeptics never handed back, or of a log older than causes.
noListing :: Listing
noListing = Listing {titles = [], silent = 0}

{- | Who answers for a cause: a lane's reviewer on a shard, which files the
cause as a finding when it holds or says in its coverage why not; or no
reviewer, settled for this reason, as for a cause no lane fits.
-}
data Owner = OwnedBy LaneSlot | Settled NonBlank
    deriving stock (Eq, Show)

{- | A lane's reviewer on a shard: the only slot that owns a cause, as a
group's reviewer is dropped at each regroup.
-}
data LaneSlot = LaneSlot {lane :: Lane, shard :: ShardRef}
    deriving stock (Eq, Show)

-- | The lane's slot this slot is, or none for a group's.
laneSlot :: Slot -> Maybe LaneSlot
laneSlot slot = case slot.reviewer of
    LaneId lane -> Just (LaneSlot lane slot.shard)
    GroupId _ -> Nothing

laneSlotOf :: LaneSlot -> Slot
laneSlotOf owner = Slot (LaneId owner.lane) owner.shard
