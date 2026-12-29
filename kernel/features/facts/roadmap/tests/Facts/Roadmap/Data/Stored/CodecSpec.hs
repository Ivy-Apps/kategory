module Facts.Roadmap.Data.Stored.CodecSpec (spec) where

import Data.Aeson (Object, Value (..), decode, object, pairs, (.=))
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Text.Lazy.Encoding (decodeUtf8, encodeUtf8)
import Facts.Roadmap.Data.Stored.Codec
import Facts.Roadmap.Data.Stored.Event
import Facts.Roadmap.Data.Stored.Item
import Facts.Roadmap.Testlib.Fixtures (itemId, itemOf, onePr, sha)
import Facts.Roadmap.Testlib.RoadmapGen (genRoadmapEvent)
import Hedgehog (cover, forAll, (===))
import Shared.Stored.StepArtifact (prUrlRule)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "a roadmap event's payload" $ do
    modifyMaxSuccess (const 500) $
        it "reads back as the event" $
            hedgehog $ do
                event <- forAll genRoadmapEvent
                for_ [minBound .. maxBound] $ \kind ->
                    cover 1 (fromString (show kind)) (roadmapEventType event == kind)

                read_ (typeOf event) (payload event) === Right event

    it "reads the same with keys a later kernel adds, at any depth" $
        hedgehog $ do
            event <- forAll genRoadmapEvent

            read_ (typeOf event) (withLaterKeys (payload event)) === Right event

    describe "fails on a word it does not know, and names it" $
        for_ unknownWords $ \(what, kind, fields) ->
            it what $
                read_ kind (fields <> itemKey)
                    `shouldSatisfy` either ("mystery" `isInfixOf`) (const False)

    it "fails on a URL of no GitHub pull request, and says what one is"
        $ for_
            [ ItemAdded (itemOf item) {pr = Just onePr}
            , ItemPrSet item onePr
            , PrSeen item onePr sha Merged
            ]
        $ \event ->
            read_ (typeOf event) (KeyMap.insert "pr_url" issue (payload event))
                `shouldSatisfy` either (Text.unpack prUrlRule `isInfixOf`) (const False)

    describe "of a change" $ do
        it "leaves out a field that is not set, and reads it back as not set" $ do
            payload (ItemChanged item unchanged) `shouldBe` itemKey
            changed itemKey `shouldBe` Right (ItemChanged item unchanged)

        it "reads an empty list as none, apart from not set" $
            changed (KeyMap.fromList ["after" .= noItems] <> itemKey)
                `shouldBe` Right
                    (ItemChanged item (Change Nothing Nothing Nothing (Just Set.empty) Nothing))

        it "refuses a null" $
            changed (KeyMap.fromList ["after" .= Null] <> itemKey) `shouldSatisfy` isLeft

    describe "of a sighting, is written byte for byte as" $
        for_ seenTexts $ \(seen, text) ->
            it (Lazy.unpack text) $
                written (PrSeen item onePr sha seen)
                    `shouldBe` "{\"item\":\"log\",\"pr_url\":\"https://github.com/acme/widgets/pull/1\",\"head_sha\":\"0123456789abcdef0123456789abcdef01234567\",\"seen\":"
                        <> text
                        <> "}"
  where
    changed = read_ "roadmap_item_changed"
    unchanged = Change Nothing Nothing Nothing Nothing Nothing
    noItems = [] :: [Text]
    issue = "https://github.com/acme/widgets/issues/1"

-- | A payload per closed word, holding one no case names.
unknownWords :: [(String, Text, Object)]
unknownWords =
    [ ("a role", "roadmap_item_changed", KeyMap.fromList ["role" .= mystery])
    , ("an end", "roadmap_item_changed", KeyMap.fromList ["until" .= mystery])
    , ("a sighting", "roadmap_pr_seen", seen (kindOf mystery))
    ,
        ( "a pending"
        , "roadmap_pr_seen"
        , seen (object ["kind" .= text "unfinished", "pending" .= mystery])
        )
    ,
        ( "a why"
        , "roadmap_pr_seen"
        , seen (object ["kind" .= text "cannot", "why" .= kindOf mystery])
        )
    , ("a park", "roadmap_item_parked", KeyMap.fromList ["park" .= kindOf mystery])
    ,
        ( "a release"
        , "roadmap_item_released"
        , KeyMap.fromList ["release" .= kindOf mystery]
        )
    ,
        ( "a source"
        , "roadmap_item_added"
        , KeyMap.insert "source" (kindOf mystery) (payload (ItemAdded (itemOf item)))
        )
    ]
  where
    mystery = text "mystery"
    kindOf word = object ["kind" .= word]
    text word = word :: Text
    seen sighting =
        KeyMap.fromList
            [ "pr_url" .= text "https://github.com/acme/widgets/pull/1"
            , "head_sha" .= text "0123456789abcdef0123456789abcdef01234567"
            , "seen" .= sighting
            ]

-- | Every word of a sighting, and of why one cannot merge, as stored logs spell it.
seenTexts :: [(Seen, Lazy.Text)]
seenTexts =
    [
        ( SeenUnmerged (Unfinished NeedsWork)
        , "{\"kind\":\"unfinished\",\"pending\":\"needs_work\"}"
        )
    ,
        ( SeenUnmerged (Unfinished ChecksRunning)
        , "{\"kind\":\"unfinished\",\"pending\":\"checks_running\"}"
        )
    , (SeenUnmerged CanMerge, "{\"kind\":\"can_merge\"}")
    ,
        ( SeenUnmerged (Cannot (HasObstacle NotApproved))
        , "{\"kind\":\"cannot\",\"why\":{\"kind\":\"not_approved\"}}"
        )
    ,
        ( SeenUnmerged (Cannot (HasObstacle ChangesRequested))
        , "{\"kind\":\"cannot\",\"why\":{\"kind\":\"changes_requested\"}}"
        )
    ,
        ( SeenUnmerged (Cannot (HasObstacle Commented))
        , "{\"kind\":\"cannot\",\"why\":{\"kind\":\"commented\"}}"
        )
    ,
        ( SeenUnmerged (Cannot (HasObstacle Conflicting))
        , "{\"kind\":\"cannot\",\"why\":{\"kind\":\"conflicting\"}}"
        )
    ,
        ( SeenUnmerged (Cannot (HasObstacle Blocked))
        , "{\"kind\":\"cannot\",\"why\":{\"kind\":\"blocked\"}}"
        )
    ,
        ( SeenUnmerged (Cannot (HasObstacle OtherBase))
        , "{\"kind\":\"cannot\",\"why\":{\"kind\":\"other_base\"}}"
        )
    ,
        ( SeenUnmerged (Cannot (HasObstacle AgentAtWork))
        , "{\"kind\":\"cannot\",\"why\":{\"kind\":\"agent_at_work\"}}"
        )
    ,
        ( SeenUnmerged (Cannot (LacksHeadOf (pure item)))
        , "{\"kind\":\"cannot\",\"why\":{\"kind\":\"lacks_head_of\",\"items\":[\"log\"]}}"
        )
    , (Merged, "{\"kind\":\"merged\"}")
    , (SeenUnmerged Closed, "{\"kind\":\"closed\"}")
    ]

item :: ItemId
item = itemId "log"

itemKey :: Object
itemKey = KeyMap.fromList ["item" .= itemIdText item]

-- | The payload as the log stores it.
payload :: RoadmapEvent -> Object
payload =
    fromMaybe (error "a payload is one JSON object")
        . decode
        . encodeUtf8
        . written

-- | Its very text in the log.
written :: RoadmapEvent -> Lazy.Text
written = decodeUtf8 . encodingToLazyByteString . pairs . roadmapEventData

typeOf :: RoadmapEvent -> Text
typeOf = roadmapEventTypeText . roadmapEventType

read_ :: Text -> Object -> Either String RoadmapEvent
read_ kind obj = case Map.lookup kind (Map.fromList roadmapEventDecoders) of
    Just decoder -> parseEither decoder obj
    Nothing -> Left "no such event type"

withLaterKeys :: Object -> Object
withLaterKeys = KeyMap.insert "a_later_key" (Bool True) . fmap inside
  where
    inside = \case
        Object inner -> Object (withLaterKeys inner)
        other -> other
