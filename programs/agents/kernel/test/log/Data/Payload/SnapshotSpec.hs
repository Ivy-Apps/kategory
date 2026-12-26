{- | The event payload corpus (ADR 0023): one frozen fixture under
@test/golden/events/<type>/v<N>.json@ for every type and version the kernel
reads, so a row an old run wrote keeps reading. The catalogue is derived from
the decoder, never hand-listed, so a new type or a version bump without its
fixture fails here. Fixtures are never regenerated: a missing one fails. Only a
type that never reached main and has no row in a real store may change its v1.

A fixture holds one payload of its type. @test/golden/event-cases.tsv@ holds the
rest: a case a line, its event type, payload version and payload, for every shape
the kernel writes. It is append-only, and read here, never as a golden, so no
run writes an @.actual@ of it for @kernel-accept@ to move.
-}
module Data.Payload.SnapshotSpec (spec) where

import Control.Monad (unless)
import Data.Aeson (Value (..), decodeStrictText)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isUpper)
import Data.Entity.Event (EventRow (..))
import Data.Foldable (traverse_)
import Data.Int (Int64)
import Data.List (group, sort, unfoldr)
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
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Hedgehog (footnote, forAll, (===))
import State.Category.Flow (unqualify)
import State.Files (packageFiles)
import State.Run.Event (Envelope (..))
import State.Run.EventGen (genEnvelope)
import Test.Hspec (Spec, beforeAll, describe, expectationFailure, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)
import Text.Read (readMaybe)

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

    traverse_
        ( \entry ->
            it (fixtureOf entry) $
                Text.readFile (fixtureOf entry) >>= expectation entry . Text.strip
        )
        catalogue

    it "reads every frozen case, and writes today's back as the same JSON" $
        frozenCases
            >>= traverse_ (\r -> expectation (Live r.eventType r.schemaVersion) r.payload)

    -- One generated event holds few of the shapes, so this takes many.
    beforeAll (foldMap writtenShapes <$> frozenCases)
        . modifyMaxSuccess (const 5000)
        . it "holds a frozen case for every shape the kernel writes"
        $ \frozen -> hedgehog $ do
            e <- forAll genEnvelope
            footnote
                ("if the shape is new, append to " <> frozenFile <> ":\n" <> caseLine e)
            Set.toList (Set.difference (shapes e) frozen) === []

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
expectation :: Entry -> Text -> IO ()
expectation entry payload = case entry of
    Live name version -> known (decodeRow shipped (row name version payload)) $
        \e ->
            unless (version < versionOf shipped name) $
                let written = eventRow e
                 in (written.eventType, json written.payload)
                        `shouldBe` (name, json payload)
    Alias old new -> known (decodeRow shipped (row old 1 payload)) $
        \e -> (eventRow e).eventType `shouldBe` new
    Retired name -> case decodeRow shipped (row name 1 payload) of
        Payload.Retired _ -> pure ()
        other -> expectationFailure (show other)
  where
    known :: Decoded -> (Envelope -> IO ()) -> IO ()
    known decoded check = case decoded of
        Known e -> check e
        other -> expectationFailure (show other)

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

frozenFile :: FilePath
frozenFile = "test/golden/event-cases.tsv"

frozenCases :: IO [EventRow]
frozenCases = do
    file <- Text.readFile frozenFile
    case Text.lines file of
        "type\tversion\tpayload" : cases -> traverse frozenCase cases
        _ -> fail (frozenFile <> " lacks its header line")
  where
    frozenCase line = case Text.splitOn "\t" line of
        [kind, version, payload]
            | Just v <- readMaybe (Text.unpack version) -> pure (row kind v payload)
        _ -> fail (frozenFile <> " holds a line that is no case: " <> Text.unpack line)

-- | An event as its line in the frozen file.
caseLine :: Envelope -> String
caseLine e =
    Text.unpack $
        Text.intercalate
            "\t"
            [written.eventType, Text.pack (show written.schemaVersion), written.payload]
  where
    written = eventRow e

{- | The shapes a frozen case pins as written: an older version's case pins only
that it reads.
-}
writtenShapes :: EventRow -> Set Text
writtenShapes frozen = case decodeRow shipped frozen of
    Known e | frozen.schemaVersion == versionOf shipped frozen.eventType -> shapes e
    Known _ -> Set.empty
    Payload.Retired _ -> Set.empty
    Payload.Unknown _ -> Set.empty

{- | What an event's row pins of the codec, under its type: each constructor the
event holds, so each word of a closed set, and each key path of its payload,
where an object with a @kind@ is named by it.
-}
shapes :: Envelope -> Set Text
shapes e =
    Set.fromList . map ((snd (unqualify written.eventType) <> " ") <>) $
        constructors <> foldMap (keyPaths "") (decodeStrictText written.payload)
  where
    written = eventRow e

    constructors = [Text.pack word | word@(c : _) <- unfoldr token (show e.event), isUpper c]

    token shown = case lex shown of
        [("", _)] -> Nothing
        [found] -> Just found
        _ -> error ("no Haskell token starts: " <> take 80 shown)

    keyPaths :: Text -> Value -> [Text]
    keyPaths at = \case
        Object fields ->
            let here = at <> foldMap kindOf (KeyMap.lookup "kind" fields) <> "."
             in concat
                    [ path : if free key then [] else keyPaths path value
                    | (key, value) <- KeyMap.toList fields
                    , let path = here <> Key.toText key
                    ]
        Array items -> foldMap (keyPaths (at <> "[]")) items
        _ -> []

    kindOf = \case
        String kind -> "{" <> kind <> "}"
        _ -> ""

    -- A stopgap's value is any JSON the user gave.
    free key = written.eventType == "stopgap_set" && key == "value"
