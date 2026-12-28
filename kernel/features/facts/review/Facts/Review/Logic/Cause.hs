{- | The causes a review's skeptics found that hold, each a line of its
hand-back that starts with @C<n>.@, as the skeptic's Output asks: @C1. <cause>
- verified, path:line@. The kernel reads them per hand-back and numbers
them across every skeptic, so two skeptics' @C1@ never clash.
-}
module Facts.Review.Logic.Cause (
    Cause (..),
    listing,
    causes,
    causeTitles,
    Unowned (..),
    unownedCauses,
    ownedBy,
) where

import Data.List (genericLength)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Stored.Slot (Slot (..))
import Facts.Review.Logic.Handback (numberedHeader)
import Shared.Stored.StepArtifact (NonBlank, parseNonBlank)
import Facts.Review.Data.Stored.Cause (CauseId, causeIds, causeIdText, parseCauseId, Listing (..), noListing, Owner (..), LaneSlot (..), laneSlot, laneSlotOf)

-- | One cause a skeptic found that holds: its id in the review and its line as written.
data Cause = Cause {id :: CauseId, title :: NonBlank}
    deriving stock (Eq, Show)

-- | The listing of these skeptic hand-backs.
listing :: [Text] -> Listing
listing handbacks =
    Listing
        { titles = concat perHandback
        , silent = genericLength (filter null perHandback)
        }
  where
    perHandback = map causeTitles handbacks

-- | The causes of a listing, numbered from C1.
causes :: Listing -> [Cause]
causes listed = zipWith Cause causeIds listed.titles

{- | The title of each cause line of one hand-back: a line @C<n>@ starts,
bold, bulleted or closed with @.@ or @:@ alike ('numberedHeader'),
less that id. A cause line with a blank title lists nothing.
-}
causeTitles :: Text -> [NonBlank]
causeTitles = mapMaybe causeTitle . Text.lines

causeTitle :: Text -> Maybe NonBlank
causeTitle line = do
    header <- numberedHeader 'C' (Text.replace "**" "" line)
    parseNonBlank (Text.strip (Text.dropWhile (`elem` separators) (afterId header)))
  where
    afterId = Text.stripStart . snd . Text.breakOn " "
    separators = ['-', ':'] :: [Char]

-- | A cause the plan leaves with no reviewer to answer for it.
data Unowned
    = -- | No owner and not settled.
      NoOwner CauseId
    | -- | Owned by a lane's slot no plant made.
      NotPlanted CauseId LaneSlot
    deriving stock (Eq, Show)

{- | Each of these causes left with no reviewer by these owners, the latest
per cause, over these planted slots: every slot planted so far and the
plan's own plants, so a re-plan keeps the owners of slots it keeps.
-}
unownedCauses :: [Cause] -> Map CauseId Owner -> Set Slot -> [Unowned]
unownedCauses listed owners planted = mapMaybe unowned listed
  where
    unowned cause = case Map.lookup cause.id owners of
        Nothing -> Just (NoOwner cause.id)
        Just (Settled _) -> Nothing
        Just (OwnedBy owner)
            | Set.member (laneSlotOf owner) planted -> Nothing
            | otherwise -> Just (NotPlanted cause.id owner)

-- | The causes of a listing this slot owns, in their order: none for a group's.
ownedBy :: Slot -> Map CauseId Owner -> [Cause] -> [Cause]
ownedBy slot owners = case laneSlot slot of
    Just owner -> filter ((== Just (OwnedBy owner)) . (`Map.lookup` owners) . (.id))
    Nothing -> const []
