-- | Generators of roadmap items, of single events, and of whole roadmaps the kernel accepts.
module Facts.Roadmap.Testlib.RoadmapGen (
    genItemId,
    genRoadmapEvent,
    genSeen,
    Accepted (..),
    genAccepted,
    genAcceptedAfter,
    genEndedRoadmap,
    genWatched,
) where

import Control.Monad (foldM)
import Data.List (genericLength)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.StepArtifact (
    NonBlank,
    PrAddress (..),
    Repo (..),
    Url (..),
    parseNonBlank,
 )
import Shared.Stored.Text (Verbatim, parseVerbatim)
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.IdGen (genEventRef)

-- | Accepted events, oldest first, and their roadmap: each was logged 'at' its place in the list.
data Accepted = Accepted {events :: [RoadmapEvent], roadmap :: Roadmap}
    deriving stock (Show)

{- | Events drawn at random, each on the roadmap so far, and kept when 'decide'
accepts them.
-}
genAccepted :: Gen Accepted
genAccepted = genAcceptedAfter 100 []

-- | The same after these events, of which it keeps those accepted, with so many tries at most.
genAcceptedAfter :: Int -> [RoadmapEvent] -> Gen Accepted
genAcceptedAfter most begin = do
    tries <- Gen.int (Range.constant 0 most)
    foldM
        (\accepted () -> logging accepted <$> genNextEvent accepted.roadmap)
        (foldl logging (Accepted [] emptyRoadmap) begin)
        (replicate tries ())
  where
    logging accepted event =
        either (const accepted) (Accepted (accepted.events <> [event])) $
            decide (at (genericLength accepted.events)) event accepted.roadmap

{- | A roadmap, and how some of its sessions ended. It begins with a chain of
items whose pull requests were seen, as one item on another is rare by chance.
-}
genEndedRoadmap :: Gen (Map SessionId Ended, Roadmap)
genEndedRoadmap = do
    begin <-
        foldMap
            genSeenItem
            [(lower, onePr, []), (other, otherPr, [lower]), (upper, thirdPr, [other])]
    roadmap <- (.roadmap) <$> genAcceptedAfter 30 begin
    ended <-
        traverse (const (Gen.maybe Gen.enumBounded)) (Map.fromSet id (sessions roadmap))
    pure (Map.mapMaybe id ended, roadmap)
  where
    genSeenItem (item, pr, needs) = do
        seen <- genSeen
        repo <- genRepo
        let own = pr {repo = repo}
        pure
            [ ItemAdded (itemWith Engineer needs item)
            , endsAtMerge item
            , ItemPrSet item own
            , PrSeen item own sha seen
            ]
    -- Mostly one repository: an item is never built on one of another.
    genRepo = Gen.frequency [(5, pure onePr.repo), (1, pure onePrInOtherRepo.repo)]
    sessions roadmap =
        Set.fromList
            [start.session | item <- items roadmap, start <- allStartsOf roadmap item.id]

{- | A roadmap whose every sighting is logged as the watch logs it, where no
branch ever holds a final head. Its first two items can be stacked late.
-}
genWatched :: Gen Roadmap
genWatched = do
    accepted <- genAcceptedAfter 40 begin
    pure . foldl watching emptyRoadmap $ zip [0 ..] accepted.events
  where
    begin =
        [ added
        , endsAtMerge lower
        , prSet
        , addedUpper
        , endsAtMerge upper
        , ItemPrSet upper otherPr
        , PrSeen upper otherPr sha (SeenUnmerged CanMerge)
        ]
    watching roadmap (n, event) =
        either (error . show) id (decide (at n) (watched roadmap event) roadmap)
    watched roadmap = \case
        PrSeen item pr head' seen ->
            PrSeen item pr head' (sighted (const Lacks) roadmap item seen)
        event@(ItemAdded _) -> event
        event@(ItemChanged _ _) -> event
        event@(ItemDropped _) -> event
        event@(ItemMovedFirst _) -> event
        event@(ItemPrSet _ _) -> event
        event@CodeTakenOut {} -> event
        event@ItemBuilding {} -> event
        event@PrLeftOpen {} -> event
        event@(ItemParked _ _) -> event
        event@(ItemReleased _ _) -> event
        event@(DeployRequested _) -> event
        event@(DeployLive _) -> event

-- | Mostly an event that fits an item the roadmap has, else any at all.
genNextEvent :: Roadmap -> Gen RoadmapEvent
genNextEvent roadmap = case items roadmap of
    [] -> genAdd
    live ->
        Gen.frequency
            [(2, genAdd), (1, genRoadmapEvent), (12, Gen.element live >>= fitting)]
  where
    genAdd = ItemAdded <$> genItemNeeding (Gen.subset ids)
    ids = Set.fromList (map (.id) (items roadmap))
    fitting item = genEventOf item (progressOf roadmap item.id)

genEventOf :: Item -> Progress -> Gen RoadmapEvent
genEventOf item progress =
    Gen.frequency $
        [ (1, ItemChanged item.id <$> genChange)
        , (1, pure (ItemDropped item.id))
        , (1, pure (ItemMovedFirst item.id))
        , (2, ItemPrSet item.id <$> genPrAddress)
        , (4, ItemBuilding item.id <$> genSessionId <*> Gen.subset item.after)
        , (1, PrLeftOpen item.id <$> genSha <*> genNonBlank)
        , (2, ItemParked item.id <$> genPark)
        , (1, ItemReleased item.id <$> genRelease)
        , (3, Gen.element [DeployRequested item.id, DeployLive item.id])
        ]
            <> [(6, PrSeen item.id own <$> genSha <*> genRarelyMerged) | Just own <- [item.pr]]
            <> [ (10, CodeTakenOut item.id <$> Gen.element lowers <*> genNonBlank)
               | Unmerged underway <- [progress]
               , let lowers = Set.toList (bases underway)
               , not (null lowers)
               ]

-- | Few ids, so that items need and name each other.
genItemId :: Gen ItemId
genItemId =
    Gen.mapMaybe
        (either (const Nothing) Just . newItemId)
        ( Gen.element
            ["architecture", "ci-speed", "deploy", "h\228ndover", "log", "observability"]
        )

genItem :: Gen Item
genItem = genItemNeeding genItemIds

genItemNeeding :: Gen (Set ItemId) -> Gen Item
genItemNeeding genNeeds =
    Item
        <$> genItemId
        <*> genIssues
        <*> genEventRef
        <*> Gen.enumBounded
        <*> genNeeds
        <*> Gen.enumBounded
        <*> Gen.maybe genPrAddress
        <*> Gen.choice [pure AddedHere, TakenFrom <$> genEventRef]

genRoadmapEvent :: Gen RoadmapEvent
genRoadmapEvent =
    Gen.choice
        [ ItemAdded <$> genItem
        , ItemChanged <$> genItemId <*> genChange
        , ItemDropped <$> genItemId
        , ItemMovedFirst <$> genItemId
        , ItemPrSet <$> genItemId <*> genPrAddress
        , CodeTakenOut <$> genItemId <*> genItemId <*> genNonBlank
        , ItemBuilding <$> genItemId <*> genSessionId <*> genItemIds
        , PrSeen <$> genItemId <*> genPrAddress <*> genSha <*> genSeen
        , PrLeftOpen <$> genItemId <*> genSha <*> genNonBlank
        , ItemParked <$> genItemId <*> genPark
        , ItemReleased <$> genItemId <*> genRelease
        , DeployRequested <$> genItemId
        , DeployLive <$> genItemId
        ]

genChange :: Gen Change
genChange =
    Change
        <$> Gen.maybe genIssues
        <*> Gen.maybe genEventRef
        <*> Gen.maybe Gen.enumBounded
        <*> Gen.maybe genItemIds
        <*> Gen.maybe Gen.enumBounded

genSeen :: Gen Seen
genSeen =
    Gen.frequency [(4, SeenUnmerged <$> genUnmerged), (1, pure Merged)]

-- | A merge is final, so few of them leave more to happen to an item.
genRarelyMerged :: Gen Seen
genRarelyMerged = Gen.frequency [(7, SeenUnmerged <$> genUnmerged), (1, pure Merged)]

genUnmerged :: Gen UnmergedPr
genUnmerged =
    Gen.choice
        [ Unfinished <$> Gen.enumBounded
        , pure CanMerge
        , Cannot <$> genWhy
        , pure Closed
        ]

genWhy :: Gen Why
genWhy =
    Gen.choice
        [ HasObstacle <$> Gen.enumBounded
        , LacksHeadOf <$> Gen.nonEmpty (Range.linear 1 3) genItemId
        ]

genPark :: Gen Park
genPark = Gen.choice [NeedsUser <$> genNonBlank, Failed <$> genNonBlank]

genRelease :: Gen Release
genRelease = Gen.choice [UserDid <$> genVerbatim, Changed <$> genNonBlank]

genItemIds :: Gen (Set ItemId)
genItemIds = Gen.set (Range.linear 0 3) genItemId

genIssues :: Gen [Url]
genIssues =
    Gen.list
        (Range.linear 0 3)
        (Url <$> Gen.element [repo <> "/issues/1", repo <> "/issues/272"])
  where
    repo = "https://github.com/acme/widgets"

genPrAddress :: Gen PrAddress
genPrAddress =
    PrAddress (Repo "acme" "widgets") <$> Gen.integral (Range.constant 1 9)

genSessionId :: Gen SessionId
genSessionId = SessionId <$> Gen.element ["session-1", "session-2", "session-3"]

genNonBlank :: Gen NonBlank
genNonBlank = Gen.mapMaybe parseNonBlank genWords

genVerbatim :: Gen Verbatim
genVerbatim = Gen.mapMaybe parseVerbatim genWords

-- | Words with spaces and line breaks, which one line refuses.
genWords :: Gen Text
genWords =
    Gen.text
        (Range.linear 1 12)
        (Gen.frequency [(8, Gen.unicode), (2, pure ' '), (1, pure '\n')])
