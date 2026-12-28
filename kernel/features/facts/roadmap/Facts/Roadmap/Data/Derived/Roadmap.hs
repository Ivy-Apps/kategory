{-# LANGUAGE DerivingVia #-}

{- | The roadmap as the run's events leave it: its items in order, a graph of
what each needs, and beside the graph how far each item came.
-}
module Facts.Roadmap.Data.Derived.Roadmap (
    Roadmap,
    Notes (..),
    Progress (..),
    Underway (..),
    Starts (..),
    Start (..),
    Reached (..),
    Sighting (..),
    LeftOpen (..),
    Landing (..),
    Deploy (..),
    emptyRoadmap,
    kind,
    items,
    progressOf,
    untouched,
    allStarts,
    everStarted,
    bases,
    openPark,
    isDone,
    hasMerged,
    seenClosed,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Void (Void, absurd)
import Engine.Plan.Work (Work)
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Principal (ChildTask (Untasked))
import Facts.Roadmap.Data.Stored.Event (Park, UnmergedPr (Closed))
import Facts.Roadmap.Data.Stored.Item (Item (..), ItemId, Until (..))
import GHC.Generics (Generic, Generically (..))
import Shared.Stored.Id (EventRef, SessionId)
import Shared.Stored.StepArtifact (NonBlank, Sha)

{- | The graph records no status of its own, hence 'Void': one status cannot
say both how far an item is and whether it may merge.
-}
type Roadmap = Work ItemId Item Void Notes

-- | What the graph does not hold, for every item ever added, dropped ones too.
data Notes = Notes
    { progress :: Map ItemId Progress
    , origins :: Map ItemId EventRef
    -- ^ The line that first added each item, in this run or in the one it was taken from.
    }
    deriving stock (Eq, Generic, Show)
    deriving (Semigroup, Monoid) via Generically Notes

-- | Two types, so nothing about a merged item can lead back to an unmerged one.
data Progress = Unmerged Underway | Landed Landing
    deriving stock (Eq, Show)

-- | An item before its merge.
data Underway = Underway
    { starts :: Starts
    , takenOut :: Set ItemId
    -- ^ The items whose code was taken out of its branch.
    , sighting :: Maybe Sighting
    -- ^ The last one of the pull request it has now.
    , leftOpen :: Maybe LeftOpen
    , park :: Maybe Park
    -- ^ The park still open.
    }
    deriving stock (Eq, Show)

-- | An item's starts, newest first, split at the last logged change: only those since count to its cap.
data Starts
    = NeverChanged [Start]
    | -- | Those since the change, then those before it.
      SinceChange [Start] [Start]
    deriving stock (Eq, Show)

data Start = Start
    { session :: SessionId
    , onto :: Set ItemId
    -- ^ The open items whose branches it built on.
    , reached :: Reached
    }
    deriving stock (Eq, Show)

-- | Whether a start ever had a finished pull request, one it began on too.
data Reached = NoFinishedPr | FinishedPr
    deriving stock (Eq, Ord, Show)

-- | What the watch saw, at this head.
data Sighting = Sighting {head :: Sha, seen :: UnmergedPr}
    deriving stock (Eq, Show)

-- | The head chief left the finished pull request open at, and why.
data LeftOpen = LeftOpen {head :: Sha, why :: NonBlank}
    deriving stock (Eq, Show)

-- | An item from its merge on.
data Landing = Landing
    { head :: Sha
    -- ^ The pull request's own last head: a squash leaves it out of main.
    , park :: Maybe Park
    -- ^ The park still open, made after the merge.
    , deploy :: Deploy
    }
    deriving stock (Eq, Show)

data Deploy = NotRequested | Requested | Live
    deriving stock (Eq, Ord, Show)

emptyRoadmap :: Roadmap
emptyRoadmap = Work.empty

{- | An item as a kind of work with no worker the graph knows: chief starts
its session. A drop frees nothing, so a needed item cannot be dropped.
-}
kind :: Work.Kind () ItemId Item Void
kind =
    Work.Kind
        { noun = "item"
        , workers = Set.empty
        , runsAs = ()
        , key = (.id)
        , after = Set.toList . (.after)
        , buildsOn = const []
        , withAfter = \needs item -> item {after = Set.fromList needs}
        , childNode = const Untasked
        , settles = absurd
        , finishedAs = Work.Open
        , enables = absurd
        , releases = Work.OnDone
        , seed = []
        }

-- | The live items, in the roadmap's order.
items :: Roadmap -> [Item]
items = Work.nodesOf kind

-- | How far the item came: 'untouched' for an id never added.
progressOf :: Roadmap -> ItemId -> Progress
progressOf roadmap item =
    Map.findWithDefault untouched item roadmap.notes.progress

-- | An item just added.
untouched :: Progress
untouched =
    Unmerged
        Underway
            { starts = NeverChanged []
            , takenOut = Set.empty
            , sighting = Nothing
            , leftOpen = Nothing
            , park = Nothing
            }

-- | Every start, newest first.
allStarts :: Starts -> [Start]
allStarts = \case
    NeverChanged starts -> starts
    SinceChange since before -> since <> before

everStarted :: Underway -> Bool
everStarted = not . null . allStarts . (.starts)

-- | The items whose code is in the item's branch: those any start built on, but for those taken out.
bases :: Underway -> Set ItemId
bases underway =
    foldMap (.onto) (allStarts underway.starts) `Set.difference` underway.takenOut

openPark :: Progress -> Maybe Park
openPark = \case
    Unmerged underway -> underway.park
    Landed landing -> landing.park

-- | Whether an item that ends so has nothing left to do.
isDone :: Until -> Progress -> Bool
isDone until' = \case
    Unmerged _ -> False
    Landed landing -> case until' of
        UntilMerged -> True
        UntilLive -> landing.deploy == Live

hasMerged :: Roadmap -> ItemId -> Bool
hasMerged roadmap item = case progressOf roadmap item of
    Unmerged _ -> False
    Landed _ -> True

-- | Its pull request was closed without a merge, and nothing changed since.
seenClosed :: Underway -> Bool
seenClosed underway = ((.seen) <$> underway.sighting) == Just Closed
