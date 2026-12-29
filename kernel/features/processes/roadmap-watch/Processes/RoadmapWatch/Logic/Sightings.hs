-- | What the watch logs of the items' pull requests, and what it must read in git before it can.
module Processes.RoadmapWatch.Logic.Sightings (
    ItemPr (..),
    openPrs,
    Look (..),
    agreed,
    HeadPair (..),
    Ancestry,
    Sightings (..),
    sightings,
    trulyLacked,
) where

import Data.List (mapAccumL)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as Set
import Facts.Roadmap.Api
import GHC.Records (HasField (..))
import Shared.Stored.Id (EventRef)
import Shared.Stored.StepArtifact (PrAddress, Sha, Url, prUrl)

-- | The pull request of an item.
newtype ItemPr = ItemPr {address :: PrAddress}
    deriving stock (Eq, Show)

instance HasField "url" ItemPr Url where
    getField pr = prUrl pr.address

-- | Those the watch asks GitHub for: the merge of one is never undone.
openPrs :: Roadmap -> [(ItemId, ItemPr)]
openPrs roadmap =
    [ (item.id, ItemPr pr)
    | item <- items roadmap
    , not (hasMerged roadmap item.id)
    , Just pr <- [item.pr]
    ]

-- | An item's pull request as GitHub shows it. One it would merge is 'CanMerge', whatever its branch lacks.
data Look = Look {pr :: PrAddress, head :: Sha, seen :: Seen}
    deriving stock (Eq, Show)

-- | The looks two replies both tell: GitHub may show a state that passes, as before a check registers.
agreed :: Map ItemId Look -> Map ItemId Look -> Map ItemId Look
agreed before = Map.filterWithKey (\item look -> Map.lookup item before == Just look)

-- | A question to git: does the branch at this head hold the lower item's final head?
data HeadPair = HeadPair {branch :: Sha, lower :: Sha}
    deriving stock (Eq, Ord, Show)

-- | The answers git gave. A read that failed is none.
type Ancestry = Map HeadPair Holds

data Sightings = Sightings
    { toLog :: [RoadmapEvent]
    -- ^ In the order to log them.
    , toRead :: Map HeadPair PrAddress
    -- ^ The questions still open, each with the pull request of that branch.
    , settled :: Set ItemId
    -- ^ The items looked at with nothing to log and no question open.
    }
    deriving stock (Eq, Show)

{- | The sightings that change the roadmap, so none for a repeat, a merged item
or a pull request the item no longer has. One that hangs on an open question
waits for its answer.

The line is any of chief's run: a sighting moves the roadmap the same at each.
-}
sightings :: EventRef -> Ancestry -> Map ItemId Look -> Roadmap -> Sightings
sightings line ancestry looks roadmap =
    Sightings
        { toLog
        , toRead = Map.unions unread
        , settled = Map.keysSet looks Set.\\ (news <> Map.keysSet unread)
        }
  where
    toLog = merges <> snd (changing line afterMerges (Map.elems judged))
    news = Set.fromList [item | PrSeen item _ _ _ <- toLog]
    -- A merge decides which heads the others are asked for, so it goes first.
    (merged, open) = Map.partition ((== Merged) . (.seen)) looks
    (afterMerges, merges) =
        changing line roadmap
            . map (\(item, look) -> prSeen item look look.seen)
            . Map.toList
            $ merged
    (unread, judged) = Map.mapEitherWithKey (judge line ancestry afterMerges) open

-- | The questions to answer first, or the sighting to log if it changes anything.
judge ::
    EventRef ->
    Ancestry ->
    Roadmap ->
    ItemId ->
    Look ->
    Either (Map HeadPair PrAddress) RoadmapEvent
judge line ancestry roadmap item look
    | couldMerge && not (null unread) && isNews =
        Left (Map.fromList [(pair, look.pr) | pair <- unread])
    | otherwise = Right (prSeen item look (seenWith answered))
  where
    seenWith :: (Sha -> Holds) -> Seen
    seenWith branch = sighted branch roadmap item look.seen
    couldMerge = seenWith (const Holds) == SeenUnmerged CanMerge
    isNews = not . null . snd . changing line roadmap $ [prSeen item look look.seen]
    unread =
        [ pair
        | lower <- Map.elems (finalHeads roadmap item)
        , let pair = HeadPair look.head lower
        , pair `Map.notMember` ancestry
        ]
    -- An open question counts as held here only where the answer cannot make a
    -- merge: it cannot merge anyway, or the log says already that it can.
    answered lower = Map.findWithDefault Holds (HeadPair look.head lower) ancestry

prSeen :: ItemId -> Look -> Seen -> RoadmapEvent
prSeen item look = PrSeen item look.pr look.head

-- | Those of the events that change the roadmap, each on the ones before it, and the roadmap after them.
changing :: EventRef -> Roadmap -> [RoadmapEvent] -> (Roadmap, [RoadmapEvent])
changing line begin = fmap catMaybes . mapAccumL step begin
  where
    step roadmap event = case decide line event roadmap of
        Right moved | moved /= roadmap -> (moved, Just event)
        Right _ -> (roadmap, Nothing)
        -- An item dropped since the question to GitHub.
        Left _ -> (roadmap, Nothing)

-- | The items whose final head git says the item's branch lacks, at the head last logged.
trulyLacked :: Ancestry -> Roadmap -> ItemId -> Set ItemId
trulyLacked ancestry roadmap item = case progressOf roadmap item of
    Landed _ -> mempty
    Unmerged underway -> foldMap (lackedAt . (.head)) underway.sighting
  where
    lackedAt branch =
        Map.keysSet
            . Map.filter (\lower -> Map.lookup (HeadPair branch lower) ancestry == Just Lacks)
            $ finalHeads roadmap item
