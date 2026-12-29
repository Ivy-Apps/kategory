{- | How a run takes the items of another run's roadmap. Taking again brings
only what is new: an item is the same one where both roadmaps have it from the
same line of the log.
-}
module Facts.Roadmap.Logic.Take (take, Taken (..), Difference (..), TakeRefusal (..)) where

import Control.Monad (foldM_, guard)
import Data.Bifunctor (first)
import Data.Foldable (traverse_)
import Data.List (find, partition, unfoldr)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Data.Derived.Roadmap
import Facts.Roadmap.Data.Stored.Event (
    Change (..),
    Park,
    RoadmapEvent (ItemAdded),
 )
import Facts.Roadmap.Data.Stored.Item (Item (..), ItemId, Source (..))
import Facts.Roadmap.Logic.Decide (Refusal, decide)
import Shared.Stored.Id (EventRef)
import Prelude hiding (take)

data Taken = Taken
    { adds :: [Item]
    -- ^ The items to add here, each after those it needs.
    , parks :: [(ItemId, Park)]
    -- ^ The open park of each item to add, logged after the adds. Never of an item already here.
    , differences :: [Difference]
    }
    deriving stock (Eq, Show)

-- | What a take leaves as it is here, though the other roadmap has it otherwise.
data Difference
    = -- | The change that makes the item here as it is there.
      Edited ItemId Change
    | DroppedThere ItemId
    | -- | The first item is added without its need of the second, which was dropped here.
      LinkLeftOut ItemId ItemId
    deriving stock (Eq, Show)

data TakeRefusal
    = -- | These items were started or merged in the other run, or their pull request was left open there: they are that run's to finish.
      StartedThere (NonEmpty ItemId)
    | -- | The add of an item may not be logged here.
      NotAdded Refusal
    deriving stock (Eq, Show)

-- | What the second roadmap takes of the first one, all of it or nothing.
take :: Roadmap -> Roadmap -> Either TakeRefusal Taken
take theirs mine = do
    first NotAdded (foldM_ joining mine new)
    traverse_ (Left . StartedThere) . nonEmpty . filter (begunIn theirs) $
        map (.item.id) new
    Right
        Taken
            { adds = map (.item) new
            , parks =
                [ (offer.item.id, park)
                | offer <- new
                , Just park <- [openPark (progressOf theirs offer.item.id)]
                ]
            , differences = edits <> dropsThere <> linksLeftOut
            }
  where
    (here, fresh) = partition (isSame . (.item.id)) (offersOf theirs mine.dropped)
    new = needsFirst fresh
    joining roadmap offer = decide offer.origin (ItemAdded offer.item) roadmap
    isSame item = originIn theirs item == originIn mine item

    edits =
        [ Edited found.id change
        | offer <- here
        , Just found <- [Work.lookupNode kind mine offer.item.id]
        , Just change <- [changeTo found offer.item]
        ]
    dropsThere =
        [ DroppedThere item.id
        | item <- items mine
        , item.id `Set.member` theirs.dropped
        , isSame item.id
        ]
    linksLeftOut =
        [ LinkLeftOut offer.item.id need | offer <- new, need <- Set.toList offer.leftOut
        ]

-- | A live item of the other roadmap, as it would join this one.
data Offer = Offer
    { origin :: EventRef
    , item :: Item
    , leftOut :: Set ItemId
    -- ^ The items it needs there that were dropped here.
    }

-- | The live items of the other roadmap, without their links to these, which were dropped here.
offersOf :: Roadmap -> Set ItemId -> [Offer]
offersOf theirs droppedHere =
    [ Offer
        { origin
        , item =
            item
                { after = item.after `Set.difference` droppedHere
                , source = TakenFrom origin
                }
        , leftOut = item.after `Set.intersection` droppedHere
        }
    | item <- items theirs
    , Just origin <- [originIn theirs item.id]
    ]

-- | The line that first added the item, dropped or not, or nothing for an id never added.
originIn :: Roadmap -> ItemId -> Maybe EventRef
originIn roadmap item = Map.lookup item roadmap.notes.origins

-- | Again and again the first one that needs none of those left. A roadmap has no cycle, so none stays behind.
needsFirst :: [Offer] -> [Offer]
needsFirst = unfoldr $ \left -> do
    let ids = Set.fromList (map (.item.id) left)
    next <- find (Set.disjoint ids . (.item.after)) left
    Just (next, filter ((/= next.item.id) . (.item.id)) left)

{- | Whether the item is that run's to finish. One left open is, never started
there too: a take does not bring the reason here. A merged item no longer holds
its starts, so it counts as started: added here, it would look ready for a first
one.
-}
begunIn :: Roadmap -> ItemId -> Bool
begunIn roadmap item = case progressOf roadmap item of
    Unmerged underway -> everStarted underway || isJust underway.leftOpen
    Landed _ -> True

-- | The fields a change can set that the second item has otherwise, or nothing where they are all the same.
changeTo :: Item -> Item -> Maybe Change
changeTo from to = change <$ guard (change /= Change Nothing Nothing Nothing Nothing Nothing)
  where
    change =
        Change
            { issues = differing (.issues)
            , brief = differing (.brief)
            , role = differing (.role)
            , after = differing (.after)
            , until = differing (.until)
            }
    differing :: (Eq a) => (Item -> a) -> Maybe a
    differing field = field to <$ guard (field from /= field to)
