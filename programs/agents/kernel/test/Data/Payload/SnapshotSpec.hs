{- | The event payload corpus (ADR 0023): one frozen fixture under
@test/golden/events/<type>/v<N>.json@ for every type and version the kernel
reads, so a row an old run wrote keeps reading. The catalogue is derived from
the decoder, never hand-listed, so a new type or a version bump without its
fixture fails here. Fixtures are never regenerated: a missing one fails.
-}
module Data.Payload.SnapshotSpec (spec) where

import Data.Aeson (Value, decodeStrictText)
import Data.Entity.Event (EventRow (..))
import Data.Int (Int64)
import Data.List (group, sort)
import Data.Map.Strict qualified as Map
import Data.Payload.Event (
    Decoded (Known),
    decodeRow,
    eventDecoders,
    eventRow,
    outcomeParsers,
 )
import Data.Payload.Event qualified as Payload
import Data.Payload.Upcast (Upcasts (..), shipped, versionOf)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import State.Files (packageFiles)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "event payload corpus" $ do
    it "holds a fixture for every catalogue entry, and no other" $ do
        fixtures <- Set.fromList <$> packageFiles corpus
        let listed = Set.fromList (map fixtureOf catalogue)
        ( Set.toList (Set.difference listed fixtures)
            , Set.toList (Set.difference fixtures listed)
            )
            `shouldBe` ([], [])

    -- A repeated name would shadow its first decoder without a warning.
    it "names each live event type once" $
        [name | (name : _ : _) <- group (sort liveNames)] `shouldBe` []

    mapM_ (\entry -> it (fixtureOf entry) (expectation entry)) catalogue

{- | One type and version the kernel reads: a live type at one of its
versions, an old name read as another, or a type that left the domain.
-}
data Entry
    = Live Text Int64
    | Alias Text Text
    | Retired Text

-- | Every name the kernel decodes: its own event types and the steps' outcomes.
liveNames :: [Text]
liveNames = map fst eventDecoders <> Map.keys outcomeParsers

catalogue :: [Entry]
catalogue =
    [ Live name version | name <- liveNames, version <- [1 .. versionOf shipped name]
    ]
        -- A scoped outcome's version keys on its unscoped name.
        <> [Live "security/pick.final" 1]
        <> [Alias old new | (old, new) <- Map.toList shipped.aliases]
        <> map Retired (Set.toList shipped.retired)

corpus :: FilePath
corpus = "test/golden/events"

fixtureOf :: Entry -> FilePath
fixtureOf = \case
    Live name version -> at name version
    Alias old _ -> at old 1
    Retired name -> at name 1
  where
    at :: Text -> Int64 -> FilePath
    at name version = corpus <> "/" <> Text.unpack name <> "/v" <> show version <> ".json"

{- | An old version reads as today's; today's reads and writes back the same
JSON, so a shape changed in place without a bump fails.
-}
expectation :: Entry -> IO ()
expectation entry = do
    payload <- Text.strip <$> Text.readFile (fixtureOf entry)
    case entry of
        Live name version
            | version < versionOf shipped name ->
                case decodeRow shipped (row name version payload) of
                    Known _ -> pure ()
                    other -> expectationFailure (show other)
            | otherwise ->
                case decodeRow shipped (row name version payload) of
                    Known e ->
                        let written = eventRow e
                         in (written.eventType, json written.payload)
                                `shouldBe` (name, json payload)
                    other -> expectationFailure (show other)
        Alias old new -> case decodeRow shipped (row old 1 payload) of
            Known e -> (eventRow e).eventType `shouldBe` new
            other -> expectationFailure (show other)
        Retired name -> case decodeRow shipped (row name 1 payload) of
            Payload.Retired _ -> pure ()
            other -> expectationFailure (show other)
  where
    json :: Text -> Maybe Value
    json = decodeStrictText

-- | A row the CLI wrote, so its digest is NULL, of the type at the version.
row :: Text -> Int64 -> Text -> EventRow
row kind version payload =
    EventRow
        { runId = "00010203"
        , seq = 1
        , schemaVersion = version
        , eventType = kind
        , time = "2026-11-13T00:00:00.000Z"
        , sessionId = Nothing
        , headSha = Nothing
        , hookDigest = Nothing
        , payload
        }
