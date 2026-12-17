module State.Protocol.UsageSpec (spec) where

import Control.Arrow ((&&&))
import Control.Exception (evaluate)
import Data.Aeson (Value, encode, object, toJSON, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), fromGregorian)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Hedgehog (Gen, assert, evalEither, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Protocol.Usage (
    CacheWrite (..),
    EnvelopeError,
    OtlpUsage (..),
    Raw (..),
    Reported (Reported),
    Sender (..),
    Source (..),
    TextField (..),
    UsageError (..),
    claudeCodeRequestEvent,
    decodeOtlpLogs,
    normalized,
    parseUsageRow,
    reasoningTokens,
 )
import State.Protocol.Usage qualified as Usage
import State.Protocol.UsageGen (genRaw, genReported)
import State.Run.Event (SessionId (..))
import State.Run.Id (AgentId (..), Key (..))
import State.Show (timeText)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Usage" $ do
    it "keeps every total and the reasoning of the counts it takes" . hedgehog $ do
        raw <- forAll genRaw
        row <- evalEither (parseUsageRow raw)
        Usage.inputTokens row === raw.input
        Usage.cacheWriteTokens row.cacheWrite === raw.cacheWrite
        row.cacheRead === raw.cacheRead
        row.output === raw.output
        reasoningTokens row === reasoningOf raw.source

    it
        "splits the cache writes when the 5-minute and 1-hour counts add up to the total"
        $ (.cacheWrite) <$> parseUsageRow good
            `shouldBe` Right Split {fiveMinutes = 30, oneHour = 10}

    describe "keeps the cache writes' total alone" $ do
        it "when the split does not add up to it" $
            (.cacheWrite) <$> parseUsageRow good {cacheWrite1h = Just 11}
                `shouldBe` Right (Unsplit 40)
        it "when a part of the split is missing" $
            (.cacheWrite) <$> parseUsageRow good {cacheWrite5m = Nothing}
                `shouldBe` Right (Unsplit 40)

    it
        "makes a request of no agent the lead's, one of an agent that agent's and its parent's"
        $ map
            (fmap (senderIds . (.agent)) . parseUsageRow)
            [ good {agent = Nothing}
            , good {parentAgent = Just "afedcba9876543210"}
            ]
            `shouldBe` [ Right Nothing
                       , Right
                            (Just (AgentId "a0123456789abcdef", Just (AgentId "afedcba9876543210")))
                       ]

    describe "refuses" $ do
        it "an empty request id" $
            refusal good {requestId = ""} `shouldBe` Just (Empty RequestIdField)
        it "an empty session" $
            refusal good {session = ""} `shouldBe` Just (Empty SessionField)
        it "an empty agent" $
            refusal good {agent = Just ""} `shouldBe` Just (Empty AgentField)
        it "an empty parent agent" $
            refusal good {parentAgent = Just ""} `shouldBe` Just (Empty ParentAgentField)
        it "a parent agent of the session's lead" $
            refusal good {agent = Nothing, parentAgent = Just "a0123456789abcdef"}
                `shouldBe` Just LeadWithParent
        it "an agent that is its own parent" $
            refusal good {parentAgent = Just "a0123456789abcdef"} `shouldBe` Just OwnParent
        it "an empty model" $
            refusal good {model = ""} `shouldBe` Just (Empty ModelField)
        it "an empty effort" $
            refusal good {source = Hook (Just "") Nothing}
                `shouldBe` Just (Empty EffortField)
        it "a leap second, which the store's time has no spelling of" $
            refusal good {time = leapSecond} `shouldBe` Just (TimeOutOfProfile leapSecond)
        it "cache reads and writes past the input" $
            refusal good {input = 89} `shouldBe` Just CacheOverInput
        it "reasoning past the output" $
            refusal good {source = Plugin (Just 21)} `shouldBe` Just ReasoningOverOutput
        it "an input past a SQLite INTEGER" $
            refusal good {input = 2 ^ (63 :: Int)} `shouldBe` Just TooLarge
        it "an output past a SQLite INTEGER" $
            refusal good {output = 2 ^ (63 :: Int)} `shouldBe` Just TooLarge

    describe "normalized" $ do
        it "makes a row of every request a harness reports, each part within its total"
            . hedgehog
            $ do
                reported <- forAll genReported
                row <- evalEither (parseUsageRow (normalized session Main reported))
                assert
                    (row.cacheRead + Usage.cacheWriteTokens row.cacheWrite <= Usage.inputTokens row)
                assert (sum (reasoningTokens row) <= row.output)

        it
            "adds the cache's reads and writes to a hook's input, its output kept as it holds the thinking"
            $ ((,) <$> Usage.inputTokens <*> (.output))
                <$> parseUsageRow
                    (normalized session Main (reportedBy (Hook (Just "high") (Just 5))))
                `shouldBe` Right (100, 20)

        it "adds a plugin's reasoning to its output, as OpenCode leaves it out" $
            (.output)
                <$> parseUsageRow (normalized session Main (reportedBy (Plugin (Just 5))))
                `shouldBe` Right 25

        it "makes a lead's request no agent's, a subagent's its own, each the session's" $
            map
                ( \key ->
                    ((.session) &&& (.agent)) (normalized session key (reportedBy (Plugin Nothing)))
                )
                [Main, AgentKey (AgentId "a0123456789abcdef")]
                `shouldBe` [("session-1", Nothing), ("session-1", Just "a0123456789abcdef")]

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
                whole.rows === concatMap (.rows) apart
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
            let huge = object ["intValue" .= Text.replicate 1000000 "9"]
                record =
                    replaceAttribute
                        "input_tokens"
                        huge
                        (apiRequest AsNumber EventTimestamp Nothing good)
                refused = decode [[record]] == Right OtlpUsage {rows = [], rejected = 1}
            done <- timeout (10 * 1000000) (evaluate refused)
            done `shouldBe` Just True
  where
    session = SessionId "session-1"
    otel = good {source = Otel (Just "high")}
    refusal = either Just (const Nothing) . parseUsageRow
    reasoningOf = \case
        Otel _ -> Nothing
        Hook _ reasoning -> reasoning
        Plugin reasoning -> reasoning
    leapSecond = UTCTime (fromGregorian 2016 12 31) 86400.5
    -- A sender's agent and parent ids: 'Sender' is only matched outside its module.
    senderIds = \case
        Lead -> Nothing
        Subagent agent parent -> Just (agent, parent)

{- | 'good' as this source reports it: 10 input tokens past the cache's 50
read and 40 written; 20 output.
-}
reportedBy :: Source Text -> Reported
reportedBy source =
    Reported
        { Usage.requestId = "req_011CVabc"
        , Usage.time = UTCTime (fromGregorian 2026 12 16) 3600
        , Usage.model = "claude-opus-4-5"
        , Usage.source
        , Usage.input = 10
        , Usage.cacheRead = 50
        , Usage.cacheWrite = 40
        , Usage.cacheWrite5m = Just 30
        , Usage.cacheWrite1h = Just 10
        , Usage.output = 20
        }

-- | A hook's request: 100 input tokens, 50 read from the cache, 40 written; 20 output, 5 reasoning.
good :: Raw
good =
    Raw
        { requestId = "req_011CVabc"
        , session = "session-1"
        , agent = Just "a0123456789abcdef"
        , parentAgent = Nothing
        , time = UTCTime (fromGregorian 2026 12 16) 3600
        , model = "claude-opus-4-5"
        , source = Hook (Just "high") (Just 5)
        , input = 100
        , cacheRead = 50
        , cacheWrite = 40
        , cacheWrite5m = Just 30
        , cacheWrite1h = Just 10
        , output = 20
        }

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
        ( record.fields
            <> [ "attributes"
                    .= [object ["key" .= key, "value" .= value] | (key, value) <- record.attributes]
               ]
        )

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
    int n = object ["intValue" .= spelled (toInteger n)]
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

-- | A record with this flaw: a time spelled only in @event.timestamp@ loses it with 'NoTime'.
flawed :: Flaw -> LogRecord -> LogRecord
flawed flaw record = case flaw of
    NoRequestId -> record {attributes = filter ((/= "request_id") . fst) record.attributes}
    NegativeCount -> replace "output_tokens" (object ["intValue" .= (-1 :: Int)])
    FractionalCount -> replace "input_tokens" (object ["intValue" .= (1.5 :: Double)])
    NoTime ->
        record {attributes = filter ((/= "event.timestamp") . fst) record.attributes}
    EmptyModel -> replace "model" (text "")
    ModelNotText -> replace "model" (object ["intValue" .= (5 :: Int)])
  where
    replace key value = replaceAttribute key value record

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
                uncurry (apiRequest ints timing) <$> genOtel
            , flawed
                <$> Gen.enumBounded
                <*> (uncurry (apiRequest AsNumber EventTimestamp) <$> genOtel)
            , genOtherEvent
            ]

-- | Another event, carrying a request's attributes: only the body names the request event.
genOtherEvent :: Gen LogRecord
genOtherEvent = do
    record <- uncurry (apiRequest AsNumber EventTimestamp) <$> genOtel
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
                            .= object
                                [ "attributes"
                                    .= [object ["key" .= ("service.name" :: Text), "value" .= text "claude-code"]]
                                ]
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
