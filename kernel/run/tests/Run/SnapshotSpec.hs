{- | The event payload corpus (ADR 0023): one frozen fixture under
@golden/events/<type>/v<N>.json@ for every type and version the kernel
reads, so a row an old run wrote keeps reading. The catalogue is derived from
the decoder, never hand-listed, so a new type or a version bump without its
fixture fails here. Fixtures are never regenerated: a missing one fails. Only a
type that never reached main and has no row in a real store may change its v1.

A fixture holds one payload of its type and version. Its other shapes sit in
@golden/events/<type>/v<N>/<case>.json@ when the kernel no longer writes them:
an old version, or a type that left the domain. Each reads as its fixture does.
@golden/event-cases.tsv@ holds a case a line, its event type, payload version
and payload, for every shape the kernel writes. It is append-only, and read
here, never as a golden, so no run writes an @.actual@ of it for @kernel-accept@
to move.
-}
module Run.SnapshotSpec (spec) where

import Control.Applicative ((<|>))
import Control.Arrow ((&&&))
import Control.Monad (guard, unless)
import Data.Aeson (Value (..), decodeStrictText)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isUpper)
import Data.Foldable (traverse_)
import Data.Int (Int64)
import Data.List (group, sort, unfoldr)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Engine.Graph.Flow (unqualify)
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.Upcast (
    Cause (..),
    DropReason (..),
    Upcaster (..),
    Upcasts (..),
    shipped,
    upcastFrom,
    versionOf,
 )
import Hedgehog (footnote, forAll, (===))
import Run.Codec (
    Decoded (Known),
    decodeRow,
    eventNames,
    eventRow,
    outcomeParsers,
 )
import Run.Codec qualified as Payload
import Run.Event (Envelope (..))
import Run.Testlib.EventGen (genEnvelope)
import Shared.Testlib.Files (packageFiles)
import System.FilePath (takeDirectory, takeExtension)
import Test.Hspec (
    Spec,
    beforeAll,
    describe,
    expectationFailure,
    it,
    runIO,
    shouldBe,
 )
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)
import Text.Read (readMaybe)

spec :: Spec
spec = describe "event payload corpus" $ do
    files <- runIO (sort <$> packageFiles corpus)

    it "holds a fixture for every catalogue entry, and no other" $
        ( Map.keys . Map.withoutKeys fixtures . Set.fromList $ files
        , filter (isNothing . entryOf) files
        )
            `shouldBe` ([], [])

    it "asks no fixture of a dropped version, under its scoped name either" $
        letGoBy "pick.final"
            `shouldBe` [ "golden/events/pick.final/v1.json"
                       , "golden/events/security/pick.final/v1.json"
                       ]

    it "asks no fixture of an old name whose version 1 is dropped" $
        letGoBy "hard_stop_crossed"
            `shouldBe` [ "golden/events/context_warned/v1.json"
                       , "golden/events/hard_stop_crossed/v1.json"
                       ]

    -- A repeated name would shadow its first decoder without a warning.
    it "names each live event type once" $
        [name | (name : _ : _) <- group (sort liveNames)] `shouldBe` []

    traverse_
        ( \(file, entry) ->
            it file $ Text.readFile file >>= expectation entry . Text.strip
        )
        [(file, entry) | file <- files, Just entry <- [entryOf file]]

    it "reads every frozen case, and writes today's back as the same JSON" $
        frozenCases
            >>= traverse_ (\r -> expectation (Live r.eventType r.schemaVersion) r.payload)

    -- Text, not JSON, so the order of the keys is held too.
    it "writes every frozen case at today's version back byte for byte" $
        frozenCases
            >>= traverse_
                (\r -> known (decodeRow shipped r) $ \e -> caseLine e `shouldBe` rowLine r)
                . filter atToday

    -- One generated event holds few of the shapes, so this takes many.
    beforeAll (foldMap writtenShapes <$> frozenCases)
        . modifyMaxSuccess (const 5000)
        . it "holds a frozen case for every shape the kernel writes"
        $ \frozen -> hedgehog $ do
            e <- forAll genEnvelope
            footnote
                ("if the shape is new, append to " <> frozenFile <> ":\n" <> caseLine e)
            Set.toList (Set.difference (shapes e) frozen) === []

-- | The fixtures no longer asked for once version 1 of this type is dropped.
letGoBy :: Text -> [FilePath]
letGoBy name = Map.keys (Map.difference fixtures (fixturesOf dropped))
  where
    dropped = shipped {upcasters = Map.insert name [Dropped why] shipped.upcasters}
    why = DropReason "its shape held no owner"

{- | One type and version the kernel reads: a live type at one of its
versions, an old name read as another, or a type that left the domain.
-}
data Entry
    = Live Text Int64
    | Alias Text Text
    | Retired Text

-- | Every name the kernel decodes: its own event types and the steps' outcomes.
liveNames :: [Text]
liveNames = eventNames <> Map.keys outcomeParsers

catalogue :: Upcasts -> [Entry]
catalogue upcasts =
    [Live name version | (name, version) <- live, not (dropped name version)]
        <> [ Alias old new
           | (old, new) <- Map.toList upcasts.aliases
           , not (dropped new 1) -- An old name's rows are at version 1.
           ]
        <> map Retired (Set.toList upcasts.retired)
  where
    live =
        [(name, version) | name <- liveNames, version <- [1 .. versionOf upcasts name]]
            -- A scoped outcome's version keys on its unscoped name.
            <> [("security/pick.final", 1)]
    dropped name version = case upcastFrom upcasts name version KeyMap.empty of
        Left (DroppedFor _) -> True
        Left NotReadable -> False
        Right _ -> False

corpus :: FilePath
corpus = "golden/events"

-- | The entry a file of the corpus samples, as its fixture or as one more case.
entryOf :: FilePath -> Maybe Entry
entryOf file = Map.lookup file fixtures <|> caseOf
  where
    caseOf = do
        guard (takeExtension file == ".json")
        Map.lookup (takeDirectory file <> ".json") fixtures

fixtures :: Map FilePath Entry
fixtures = fixturesOf shipped

-- | The fixture each catalogue entry of a kernel with these upcasts needs.
fixturesOf :: Upcasts -> Map FilePath Entry
fixturesOf = Map.fromList . map (fixtureOf &&& id) . catalogue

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
    json :: Text -> Maybe Value
    json = decodeStrictText

known :: Decoded -> (Envelope -> IO ()) -> IO ()
known decoded check = case decoded of
    Known e -> check e
    other -> expectationFailure (show other)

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
frozenFile = "golden/event-cases.tsv"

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
caseLine = rowLine . eventRow

rowLine :: EventRow -> String
rowLine r =
    Text.unpack $
        Text.intercalate "\t" [r.eventType, Text.pack (show r.schemaVersion), r.payload]

-- | Whether the kernel still writes the row's type at the row's version.
atToday :: EventRow -> Bool
atToday r = r.schemaVersion == versionOf shipped r.eventType

{- | The shapes a frozen case pins as written: an older version's case pins only
that it reads.
-}
writtenShapes :: EventRow -> Set Text
writtenShapes frozen = case decodeRow shipped frozen of
    Known e | atToday frozen -> shapes e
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
