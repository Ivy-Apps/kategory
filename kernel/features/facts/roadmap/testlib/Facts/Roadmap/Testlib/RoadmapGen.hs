-- | Generators of roadmap items and events, one event apart from the next.
module Facts.Roadmap.Testlib.RoadmapGen (genItemId, genItem, genRoadmapEvent, genSeen) where

import Data.Set (Set)
import Data.Text (Text)
import Facts.Roadmap.Api
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Id (EventRef (..), SessionId (..), parseRunId)
import Shared.Stored.StepArtifact (NonBlank, Url (..), parseNonBlank)
import Shared.Stored.Text (Verbatim, parseVerbatim)
import Shared.Testlib.ArtifactGen (genSha)

-- | Few ids, so that items need and name each other.
genItemId :: Gen ItemId
genItemId =
    Gen.mapMaybe
        (either (const Nothing) Just . newItemId)
        ( Gen.element
            ["architecture", "ci-speed", "deploy", "h\228ndover", "log", "observability"]
        )

genItem :: Gen Item
genItem =
    Item
        <$> genItemId
        <*> genIssues
        <*> genEventRef
        <*> Gen.enumBounded
        <*> genItemIds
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
    Gen.choice
        [ Unfinished <$> Gen.enumBounded
        , pure CanMerge
        , Cannot <$> genWhy
        , pure Merged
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
    Url <$> Gen.element [repo <> "/pull/1", repo <> "/pull/2", repo <> "/pull/276"]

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
