-- | Generators of roadmap items, of single events, and of whole roadmaps the kernel accepts.
module Facts.Roadmap.Testlib.RoadmapGen (
    genItemId,
    genItem,
    genRoadmapEvent,
    genSeen,
    Accepted (..),
    genAccepted,
    genAcceptedAfter,
) where

import Control.Monad (foldM)
import Data.List (genericLength)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures (at)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Show (tshow)
import Shared.Stored.Id (EventRef (..), SessionId (..), parseRunId)
import Shared.Stored.StepArtifact (NonBlank, Url (..), parseNonBlank)
import Shared.Stored.Text (Verbatim, parseVerbatim)
import Shared.Testlib.ArtifactGen (genSha)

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
        , (2, ItemPrSet item.id <$> genPrUrl)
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
        <*> Gen.maybe genPrUrl
        <*> Gen.choice [pure AddedHere, TakenFrom <$> genEventRef]

genRoadmapEvent :: Gen RoadmapEvent
genRoadmapEvent =
    Gen.choice
        [ ItemAdded <$> genItem
        , ItemChanged <$> genItemId <*> genChange
        , ItemDropped <$> genItemId
        , ItemMovedFirst <$> genItemId
        , ItemPrSet <$> genItemId <*> genPrUrl
        , CodeTakenOut <$> genItemId <*> genItemId <*> genNonBlank
        , ItemBuilding <$> genItemId <*> genSessionId <*> genItemIds
        , PrSeen <$> genItemId <*> genPrUrl <*> genSha <*> genSeen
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
    Gen.frequency [(4, genUnmerged), (1, pure Merged)]

-- | A merge is final, so few of them leave more to happen to an item.
genRarelyMerged :: Gen Seen
genRarelyMerged = Gen.frequency [(7, genUnmerged), (1, pure Merged)]

genUnmerged :: Gen Seen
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
        [ Gen.element
            [ NotApproved
            , ChangesRequested
            , Commented
            , Conflicting
            , Blocked
            , OtherBase
            , AgentAtWork
            ]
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

genPrUrl :: Gen Url
genPrUrl =
    (\number -> Url (repo <> "/pull/" <> tshow number))
        <$> Gen.int (Range.constant 1 9)

repo :: Text
repo = "https://github.com/acme/widgets"

genEventRef :: Gen EventRef
genEventRef =
    EventRef
        <$> Gen.mapMaybe parseRunId (Gen.text (Range.linear 1 8) Gen.unicode)
        <*> Gen.integral (Range.linear 0 100000)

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
