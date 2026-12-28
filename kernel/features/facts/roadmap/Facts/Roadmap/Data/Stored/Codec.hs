{- | The JSON of a roadmap event's payload: one object, its keys by type. A key
no case names is ignored (RFC 7493 s4.2, Must-Ignore), a word no case names
fails with that word, and an optional key is left out, never null.
-}
module Facts.Roadmap.Data.Stored.Codec (
    roadmapEventData,
    roadmapEventDecoders,
    itemIdNamed,
) where

import Data.Aeson (
    Encoding,
    Key,
    Object,
    Series,
    Value,
    pairs,
    (.:),
    (.:!),
    (.=),
 )
import Data.Aeson.Encoding (pair)
import Data.Aeson.Types (Parser)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Data.Stored.Event
import Facts.Roadmap.Data.Stored.Item
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (
    EventRef,
    SessionId,
    eventRefText,
    parseEventRef,
    parseSessionId,
    sessionText,
 )
import Shared.Stored.StepArtifact (
    NonBlank,
    PrAddress,
    Sha,
    Url (..),
    named,
    nonBlankText,
    parseNonBlank,
    parsePrAddress,
    parseSha,
    prUrl,
    prUrlRule,
    shaText,
    tag,
    tagged,
    unknownCase,
    urlText,
 )
import Shared.Stored.Text (Verbatim, parseVerbatim, verbatimText)

roadmapEventData :: RoadmapEvent -> Series
roadmapEventData = \case
    ItemAdded item -> itemData item
    ItemChanged item change -> itemIdData item <> changeData change
    ItemDropped item -> itemIdData item
    ItemMovedFirst item -> itemIdData item
    ItemPrSet item pr -> itemIdData item <> prUrlData pr
    CodeTakenOut item lower how ->
        itemIdData item <> "lower" .= itemIdText lower <> "how" .= nonBlankText how
    ItemBuilding item session bases ->
        itemIdData item
            <> "session_id" .= sessionText session
            <> "bases" .= itemIdTexts bases
    PrSeen item pr head_ seen ->
        itemIdData item
            <> prUrlData pr
            <> headData head_
            <> pair "seen" (seenEncoding seen)
    PrLeftOpen item head_ why ->
        itemIdData item <> headData head_ <> "why" .= nonBlankText why
    ItemParked item park -> itemIdData item <> pair "park" (parkEncoding park)
    ItemReleased item release -> itemIdData item <> pair "release" (releaseEncoding release)
    DeployRequested item -> itemIdData item
    DeployLive item -> itemIdData item

-- | Each event type, as the log spells it, and how its payload reads.
roadmapEventDecoders :: [(Text, Object -> Parser RoadmapEvent)]
roadmapEventDecoders =
    [(roadmapEventTypeText kind, eventOf kind) | kind <- [minBound .. maxBound]]

eventOf :: RoadmapEventType -> Object -> Parser RoadmapEvent
eventOf kind obj = case kind of
    ItemAddedType -> ItemAdded <$> itemOf obj
    ItemChangedType -> ItemChanged <$> item <*> changeOf obj
    ItemDroppedType -> ItemDropped <$> item
    ItemMovedFirstType -> ItemMovedFirst <$> item
    ItemPrSetType -> ItemPrSet <$> item <*> pr
    CodeTakenOutType ->
        CodeTakenOut <$> item <*> itemIdAt "lower" obj <*> nonBlankAt "how" obj
    ItemBuildingType ->
        ItemBuilding <$> item <*> sessionAt obj <*> (obj .: "bases" >>= itemIdsNamed)
    PrSeenType -> PrSeen <$> item <*> pr <*> headAt obj <*> (obj .: "seen" >>= seenOf)
    PrLeftOpenType -> PrLeftOpen <$> item <*> headAt obj <*> nonBlankAt "why" obj
    ItemParkedType -> ItemParked <$> item <*> (obj .: "park" >>= parkOf)
    ItemReleasedType -> ItemReleased <$> item <*> (obj .: "release" >>= releaseOf)
    DeployRequestedType -> DeployRequested <$> item
    DeployLiveType -> DeployLive <$> item
  where
    item = itemIdAt "item" obj
    pr = obj .: "pr_url" >>= prNamed

itemData :: Item -> Series
itemData item =
    itemIdData item.id
        <> "issues" .= map urlText item.issues
        <> "brief" .= eventRefText item.brief
        <> "role" .= roleText item.role
        <> "after" .= itemIdTexts item.after
        <> "until" .= untilText item.until
        <> foldMap prUrlData item.pr
        <> pair "source" (sourceEncoding item.source)

itemOf :: Object -> Parser Item
itemOf obj =
    Item
        <$> itemIdAt "item" obj
        <*> (map Url <$> obj .: "issues")
        <*> (obj .: "brief" >>= eventRefNamed "brief")
        <*> (obj .: "role" >>= roleNamed)
        <*> (obj .: "after" >>= itemIdsNamed)
        <*> (obj .: "until" >>= untilNamed)
        <*> (obj .:! "pr_url" >>= traverse prNamed)
        <*> (obj .: "source" >>= sourceOf)

changeData :: Change -> Series
changeData change =
    foldMap (("issues" .=) . map urlText) change.issues
        <> foldMap (("brief" .=) . eventRefText) change.brief
        <> foldMap (("role" .=) . roleText) change.role
        <> foldMap (("after" .=) . itemIdTexts) change.after
        <> foldMap (("until" .=) . untilText) change.until

changeOf :: Object -> Parser Change
changeOf obj =
    Change . fmap (map Url)
        <$> (obj .:! "issues")
        <*> (obj .:! "brief" >>= traverse (eventRefNamed "brief"))
        <*> (obj .:! "role" >>= traverse roleNamed)
        <*> (obj .:! "after" >>= traverse itemIdsNamed)
        <*> (obj .:! "until" >>= traverse untilNamed)

sourceEncoding :: Source -> Encoding
sourceEncoding =
    pairs . \case
        AddedHere -> tag "added_here"
        TakenFrom line -> tag "taken_from" <> "line" .= eventRefText line

sourceOf :: Value -> Parser Source
sourceOf = tagged "source" $ \obj -> \case
    "added_here" -> pure AddedHere
    "taken_from" -> TakenFrom <$> (obj .: "line" >>= eventRefNamed "line")
    other -> unknownCase "source" other

seenEncoding :: Seen -> Encoding
seenEncoding =
    pairs . \case
        Merged -> tag "merged"
        SeenUnmerged pr -> case pr of
            Unfinished pending -> tag "unfinished" <> "pending" .= pendingText pending
            CanMerge -> tag "can_merge"
            Cannot why -> tag "cannot" <> pair "why" (whyEncoding why)
            Closed -> tag "closed"

seenOf :: Value -> Parser Seen
seenOf = tagged "sighting" $ \obj -> \case
    "unfinished" ->
        SeenUnmerged . Unfinished
            <$> (obj .: "pending" >>= named "pending" (parseByName pendingText))
    "can_merge" -> pure (SeenUnmerged CanMerge)
    "cannot" -> SeenUnmerged . Cannot <$> (obj .: "why" >>= whyOf)
    "merged" -> pure Merged
    "closed" -> pure (SeenUnmerged Closed)
    other -> unknownCase "sighting" other

pendingText :: Pending -> Text
pendingText = \case
    NeedsWork -> "needs_work"
    ChecksRunning -> "checks_running"

whyEncoding :: Why -> Encoding
whyEncoding =
    pairs . \case
        LacksHeadOf items ->
            tag "lacks_head_of" <> "items" .= fmap itemIdText items
        HasObstacle obstacle -> tag (obstacleText obstacle)

whyOf :: Value -> Parser Why
whyOf = tagged "why" $ \obj -> \case
    "lacks_head_of" -> LacksHeadOf <$> (obj .: "items" >>= traverse itemIdNamed)
    other -> HasObstacle <$> named "why" (parseByName obstacleText) other

obstacleText :: Obstacle -> Text
obstacleText = \case
    NotApproved -> "not_approved"
    ChangesRequested -> "changes_requested"
    Commented -> "commented"
    Conflicting -> "conflicting"
    Blocked -> "blocked"
    OtherBase -> "other_base"
    AgentAtWork -> "agent_at_work"

parkEncoding :: Park -> Encoding
parkEncoding =
    pairs . \case
        NeedsUser step -> tag "needs_user" <> "step" .= nonBlankText step
        Failed why -> tag "failed" <> "why" .= nonBlankText why

parkOf :: Value -> Parser Park
parkOf = tagged "park" $ \obj -> \case
    "needs_user" -> NeedsUser <$> nonBlankAt "step" obj
    "failed" -> Failed <$> nonBlankAt "why" obj
    other -> unknownCase "park" other

releaseEncoding :: Release -> Encoding
releaseEncoding =
    pairs . \case
        UserDid ws -> tag "user_did" <> "words" .= verbatimText ws
        Changed what -> tag "changed" <> "what" .= nonBlankText what

releaseOf :: Value -> Parser Release
releaseOf = tagged "release" $ \obj -> \case
    "user_did" -> UserDid <$> (obj .: "words" >>= verbatimNamed)
    "changed" -> Changed <$> nonBlankAt "what" obj
    other -> unknownCase "release" other
  where
    verbatimNamed :: Text -> Parser Verbatim
    verbatimNamed = named "words" parseVerbatim

itemIdData :: ItemId -> Series
itemIdData item = "item" .= itemIdText item

itemIdAt :: Key -> Object -> Parser ItemId
itemIdAt key obj = obj .: key >>= itemIdNamed

itemIdNamed :: Text -> Parser ItemId
itemIdNamed = either (fail . Text.unpack) pure . parseItemId

itemIdTexts :: Set ItemId -> [Text]
itemIdTexts = map itemIdText . Set.toList

itemIdsNamed :: [Text] -> Parser (Set ItemId)
itemIdsNamed = fmap Set.fromList . traverse itemIdNamed

prUrlData :: PrAddress -> Series
prUrlData pr = "pr_url" .= urlText (prUrl pr)

prNamed :: Text -> Parser PrAddress
prNamed = named (Text.unpack ("pr_url, " <> prUrlRule)) parsePrAddress

headData :: Sha -> Series
headData head_ = "head_sha" .= shaText head_

headAt :: Object -> Parser Sha
headAt obj = obj .: "head_sha" >>= named "head_sha" parseSha

sessionAt :: Object -> Parser SessionId
sessionAt obj = obj .: "session_id" >>= named "session_id" parseSessionId

nonBlankAt :: Key -> Object -> Parser NonBlank
nonBlankAt key obj = obj .: key >>= named "blank or broken line" parseNonBlank

eventRefNamed :: String -> Text -> Parser EventRef
eventRefNamed what = named (what <> ", <run>:<seq>") parseEventRef

roleNamed :: Text -> Parser Role
roleNamed = named "role" (parseByName roleText)

untilNamed :: Text -> Parser Until
untilNamed = named "until" (parseByName untilText)
