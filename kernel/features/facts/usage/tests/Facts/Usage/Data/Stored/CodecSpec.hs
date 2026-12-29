module Facts.Usage.Data.Stored.CodecSpec (spec) where

import Control.Exception (evaluate)
import Data.Aeson (ToJSON (..), Value, encode, object, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), fromGregorian)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Facts.Usage.Data.Stored.Codec (decodeOtlpLogs)
import Facts.Usage.Data.Stored.Usage (
    EnvelopeError,
    OtlpUsage (..),
    Raw (..),
    Source (..),
    claudeCodeRequestEvent,
    parseUsageRow,
 )
import Facts.Usage.Testlib.Fixtures (good)
import Facts.Usage.Testlib.UsageGen (genRaw)
import Hedgehog (Gen, evalEither, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Words (timeText)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Usage.Data.Stored.Codec" $ do
    describe "decodeOtlpLogs" $ do
        it
            "decodes a Claude Code request record to the row of its counts, however it spells its int64s and time"
            . hedgehog
            $ do
                ints <- forAll Gen.enumBounded
                timing <- forAll Gen.enumBounded
                (effort, raw) <- forAll genOtel
                row <- evalEither (parseUsageRow raw)
                decode [[apiRequest ints timing effort raw]]
                    === Right OtlpUsage {rows = [row], rejected = 0}

        it "decodes a batch alike with unknown fields and other events in it" . hedgehog $ do
            batch <- forAll (Gen.list (Range.linear 0 3) genRecords)
            noisy <- forAll (genNoisy batch)
            decodeOtlpLogs (encode noisy) === decode batch

        it
            "decodes a batch split in two to the same rows, its rejected records added up"
            . hedgehog
            $ do
                front <- forAll genRecords
                back <- forAll genRecords
                whole <- evalEither (decode [front <> back])
                apart <- evalEither (traverse (decode . pure) [front, back])
                decode [front, back] === Right whole
                whole.rows === foldMap (.rows) apart
                whole.rejected === sum (map (.rejected) apart)

        it
            "decodes Claude Code 2.1.348's api_request, its event.timestamp over its record time"
            $ do
                row <-
                    either (fail . show) pure $
                        parseUsageRow
                            good
                                { session = "f9e3dddf-28a3-4322-807d-48c82d520706"
                                , time = UTCTime (fromGregorian 2026 12 16) 71937.895
                                , source = Otel (Just "high")
                                , cacheWrite5m = Just 0
                                , cacheWrite1h = Just 0
                                }
                decodeOtlpLogs claudeCode
                    `shouldBe` Right OtlpUsage {rows = [row], rejected = 0}

        it "takes an empty request for one of no records" $
            decodeOtlpLogs "{}" `shouldBe` Right OtlpUsage {rows = [], rejected = 0}

        it "refuses a body that is no OTLP JSON logs request" $
            map
                (isLeft . decodeOtlpLogs)
                [ "not json"
                , "[]"
                , "{\"resourceLogs\":{}}"
                , "{\"resourceLogs\":[{\"scopeLogs\":[{\"logRecords\":[1]}]}]}"
                ]
                `shouldBe` [True, True, True, True]

        it "rejects a request record with a flaw, and makes no row of it" $
            map
                ( \flaw ->
                    decode [[flawed flaw (apiRequest AsNumber EventTimestamp (Just "high") otel)]]
                )
                [minBound .. maxBound]
                `shouldBe` replicate
                    (length [minBound .. maxBound :: Flaw])
                    (Right OtlpUsage {rows = [], rejected = 1})

        it "rejects a count of a million digits in seconds" $ do
            -- Sized for the quadratic Integer parse (a minute and more), a
            -- poster's body well under the wire cap.
            let huge = intValue (Text.replicate 1000000 "9")
                record =
                    replaceAttribute "input_tokens" huge $
                        apiRequest AsNumber EventTimestamp Nothing good
                refused = decode [[record]] == Right OtlpUsage {rows = [], rejected = 1}
            done <- timeout (10 * 1000000) (evaluate refused)
            done `shouldBe` Just True
  where
    otel = good {source = Otel (Just "high")}

-- | One OTLP log record: its own fields, and its attributes as key and OTLP @AnyValue@.
data LogRecord = LogRecord {fields :: [Pair], attributes :: [(Text, Value)]}
    deriving stock (Show)

-- | How a record spells its int64s: OTLP JSON takes a JSON number or a decimal string.
data IntSpelling = AsNumber | AsString
    deriving stock (Show, Bounded, Enum)

{- | Where a record carries its time: Claude Code's @event.timestamp@, the
record's time, or only the observed time beside a zero record time.
-}
data TimeSpelling = EventTimestamp | RecordTime | ObservedTime
    deriving stock (Show, Bounded, Enum)

-- | What makes a request record no row.
data Flaw
    = NoRequestId
    | NegativeCount
    | FractionalCount
    | NoTime
    | EmptyModel
    | ModelNotText
    deriving stock (Show, Bounded, Enum)

-- | The rows of an export request of one resource per list of records.
decode :: [[LogRecord]] -> Either EnvelopeError OtlpUsage
decode = decodeOtlpLogs . encode . request

request :: [[LogRecord]] -> Value
request resources =
    object
        [ "resourceLogs"
            .= [ object ["scopeLogs" .= [object ["logRecords" .= map render records]]]
               | records <- resources
               ]
        ]

render :: LogRecord -> Value
render record =
    object
        (record.fields <> ["attributes" .= map (uncurry attribute) record.attributes])

-- | Claude Code's api_request record of these OTel counts, its int64s and time spelled so.
apiRequest :: IntSpelling -> TimeSpelling -> Maybe Text -> Raw -> LogRecord
apiRequest ints timing effort raw =
    LogRecord
        { fields = ["body" .= text claudeCodeRequestEvent] <> recordTimes
        , attributes =
            [ ("session.id", text raw.session)
            , ("request_id", text raw.requestId)
            , ("model", text raw.model)
            , ("input_tokens", int (raw.input - raw.cacheRead - raw.cacheWrite))
            , ("cache_read_tokens", int raw.cacheRead)
            , ("cache_creation_tokens", int raw.cacheWrite)
            , ("output_tokens", int raw.output)
            ]
                <> optional "agent_id" text raw.agent
                <> optional "parent_agent_id" text raw.parentAgent
                <> optional "effort" text effort
                <> optional "cache_creation_5m_tokens" int raw.cacheWrite5m
                <> optional "cache_creation_1h_tokens" int raw.cacheWrite1h
                <> stamped
        }
  where
    int = intValue . spelled . toInteger
    spelled n = case ints of
        AsNumber -> toJSON n
        AsString -> toJSON (show n)
    optional key spell = foldMap (\value -> [(key, spell value)])
    nanoseconds = round (utcTimeToPOSIXSeconds raw.time * 1000000000)
    (recordTimes, stamped) = case timing of
        EventTimestamp -> ([], [("event.timestamp", text (timeText raw.time))])
        RecordTime ->
            (
                [ "timeUnixNano" .= spelled nanoseconds
                , "observedTimeUnixNano" .= spelled nanoseconds
                ]
            , []
            )
        ObservedTime ->
            ( ["timeUnixNano" .= spelled 0, "observedTimeUnixNano" .= spelled nanoseconds]
            , []
            )

text :: Text -> Value
text value = object ["stringValue" .= value]

-- | An OTLP int value, spelled as this JSON.
intValue :: (ToJSON a) => a -> Value
intValue spelled = object ["intValue" .= spelled]

-- | An OTLP attribute.
attribute :: Text -> Value -> Value
attribute key value = object ["key" .= key, "value" .= value]

-- | A record with this flaw: a time spelled only in @event.timestamp@ loses it with 'NoTime'.
flawed :: Flaw -> LogRecord -> LogRecord
flawed flaw record = case flaw of
    NoRequestId -> without "request_id"
    NegativeCount -> replace "output_tokens" (intValue (-1 :: Int))
    FractionalCount -> replace "input_tokens" (intValue (1.5 :: Double))
    NoTime -> without "event.timestamp"
    EmptyModel -> replace "model" (text "")
    ModelNotText -> replace "model" (intValue (5 :: Int))
  where
    replace key value = replaceAttribute key value record
    without key = record {attributes = filter ((/= key) . fst) record.attributes}

-- | The record with this attribute's value replaced.
replaceAttribute :: Text -> Value -> LogRecord -> LogRecord
replaceAttribute key value record =
    record
        { attributes =
            [ (name, if name == key then value else old)
            | (name, old) <- record.attributes
            ]
        }

{- | Counts as Claude Code's OTel reports them, made since 1970, and the effort they name.
Times start at 1 ms: the decoder reads a zero time as unknown, as OTLP says.
-}
genOtel :: Gen (Maybe Text, Raw)
genOtel = do
    raw <- genRaw
    effort <- Gen.maybe (Gen.element ["low", "high", "max"])
    milliseconds <- Gen.integral (Range.linear 1 (4102444800 * 1000 :: Integer))
    let time = posixSecondsToUTCTime (fromInteger milliseconds / 1000)
    pure (effort, raw {source = Otel effort, time})

-- | Records of one resource: request records that make a row, flawed ones and other events.
genRecords :: Gen [LogRecord]
genRecords =
    Gen.list (Range.linear 0 5) $
        Gen.choice
            [ do
                ints <- Gen.enumBounded
                timing <- Gen.enumBounded
                genRequest ints timing
            , flawed <$> Gen.enumBounded <*> genRequest AsNumber EventTimestamp
            , genOtherEvent
            ]

-- | A request record that makes a row, its int64s and time spelled so.
genRequest :: IntSpelling -> TimeSpelling -> Gen LogRecord
genRequest ints timing = uncurry (apiRequest ints timing) <$> genOtel

-- | Another event, carrying a request's attributes: only the body names the request event.
genOtherEvent :: Gen LogRecord
genOtherEvent = do
    record <- genRequest AsNumber EventTimestamp
    body <-
        Gen.element
            [ ["body" .= text "claude_code.managed_settings_resolved"]
            , ["body" .= text "claude_code.user_prompt"]
            , ["body" .= object ["intValue" .= (1 :: Int)]]
            , []
            ]
    pure record {fields = body}

{- | The export request of this batch with OTLP fields the decoder does not
read at every level, and other events before its records.
-}
genNoisy :: [[LogRecord]] -> Gen Value
genNoisy resources = do
    noisy <- traverse (fmap concat . traverse withOthers) resources
    pure $
        object
            [ "resourceLogs"
                .= [ object
                        [ "resource"
                            .= object ["attributes" .= [attribute "service.name" (text "claude-code")]]
                        , "schemaUrl" .= ("" :: Text)
                        , "scopeLogs"
                            .= [ object
                                    [ "scope" .= object ["name" .= ("com.anthropic.claude_code.events" :: Text)]
                                    , "logRecords" .= map render records
                                    ]
                               ]
                        ]
                   | records <- noisy
                   ]
            , "unknownField" .= True
            ]
  where
    withOthers record = do
        others <- Gen.list (Range.linear 0 2) genOtherEvent
        pure (others <> [unknownFields record])
    unknownFields record =
        record
            { fields =
                record.fields
                    <> ["severityNumber" .= (9 :: Int), "droppedAttributesCount" .= (0 :: Int)]
            , attributes =
                record.attributes
                    <> [ ("event.name", text "api_request")
                       , ("event.sequence", object ["intValue" .= (3 :: Int)])
                       , ("cost_usd", object ["doubleValue" .= (0.0123 :: Double)])
                       ]
            }

{- | An api_request export as Claude Code 2.1.348 spells one, its envelope as
it sent other events: int64 times as strings, counts as numbers. Its
event.timestamp is a millisecond before its record time.
-}
claudeCode :: Lazy.ByteString
claudeCode =
    "{\"resourceLogs\":[{\"resource\":{\"attributes\":[{\"key\":\"service.name\",\"value\":{\"stringValue\":\"claude-code\"}}],\"droppedAttributesCount\":0},\
    \\"scopeLogs\":[{\"scope\":{\"name\":\"com.anthropic.claude_code.events\",\"version\":\"2.1.348\"},\"logRecords\":[\
    \{\"timeUnixNano\":\"1797451137896000000\",\"observedTimeUnixNano\":\"1797451137896000000\",\
    \\"body\":{\"stringValue\":\"claude_code.api_request\"},\"attributes\":[\
    \{\"key\":\"session.id\",\"value\":{\"stringValue\":\"f9e3dddf-28a3-4322-807d-48c82d520706\"}},\
    \{\"key\":\"event.name\",\"value\":{\"stringValue\":\"api_request\"}},\
    \{\"key\":\"event.timestamp\",\"value\":{\"stringValue\":\"2026-12-16T19:58:57.895Z\"}},\
    \{\"key\":\"event.sequence\",\"value\":{\"intValue\":3}},\
    \{\"key\":\"model\",\"value\":{\"stringValue\":\"claude-opus-4-5\"}},\
    \{\"key\":\"cost_usd\",\"value\":{\"doubleValue\":0.0123}},\
    \{\"key\":\"input_tokens\",\"value\":{\"intValue\":10}},\
    \{\"key\":\"output_tokens\",\"value\":{\"intValue\":20}},\
    \{\"key\":\"cache_read_tokens\",\"value\":{\"intValue\":50}},\
    \{\"key\":\"cache_creation_tokens\",\"value\":{\"intValue\":40}},\
    \{\"key\":\"cache_creation_5m_tokens\",\"value\":{\"intValue\":0}},\
    \{\"key\":\"cache_creation_1h_tokens\",\"value\":{\"intValue\":0}},\
    \{\"key\":\"request_id\",\"value\":{\"stringValue\":\"req_011CVabc\"}},\
    \{\"key\":\"agent_id\",\"value\":{\"stringValue\":\"a0123456789abcdef\"}},\
    \{\"key\":\"effort\",\"value\":{\"stringValue\":\"high\"}}],\
    \\"droppedAttributesCount\":0}]}]}]}"
