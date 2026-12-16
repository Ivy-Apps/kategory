{-# LANGUAGE PatternSynonyms #-}

{- | One model request's token counts from one source, parsed into a row
the @usage@ table's CHECK constraints cannot refuse: a bad request is refused here, at
the boundary, so one batch never aborts on one bad item. Token kinds follow
the OpenTelemetry GenAI semantic conventions: input includes the cache reads
and writes, output includes the reasoning.

This module alone knows how Claude Code and OpenCode count tokens and name
their usage events ('normalized'): a stated exception to the kernel's
vendor-free rule, so each harness's quirks live in one place.
-}
module State.Protocol.Usage (
    UsageRow,
    Sender (Lead, Subagent),
    Source (..),
    CacheWrite (..),
    RequestId,
    requestIdText,
    Effort,
    effortText,
    Raw (..),
    Reported (..),
    normalized,
    claudeCodeRequestEvent,
    openCodeMessageEvent,
    UsageError (..),
    TextField (..),
    parseUsageRow,
    inputTokens,
    cacheWriteTokens,
    reasoningTokens,
    OtlpUsage (..),
    EnvelopeError,
    envelopeErrorText,
    decodeOtlpLogs,
) where

import Control.Applicative ((<|>))
import Control.Monad ((>=>))
import Data.Aeson (
    Object,
    Value (..),
    eitherDecode,
    parseJSON,
    withObject,
    (.:),
    (.:?),
 )
import Data.Aeson.Key qualified as Aeson
import Data.Aeson.Types (Parser, parseEither, parseMaybe)
import Data.Bifunctor (bimap)
import Data.ByteString.Lazy qualified as Lazy
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ratio ((%))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Text.Read
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import GHC.Records (HasField (..))
import Numeric.Natural (Natural)
import State.Run.Event (ModelId, SessionId (..), parseModelId, parseSessionId)
import State.Run.Id (AgentId (..), Key (..))
import State.Show (parseTimeText, timeText)

{- | A request's counts as one source reported them. Built only by
'parseUsageRow': the output holds the reasoning the source carries, and every
count fits a SQLite INTEGER.
-}
newtype UsageRow = Checked Fields
    deriving stock (Eq, Show)

{- | The fields behind a 'UsageRow', exported only as read-only 'HasField'
instances: a record update outside this module would skip 'parseUsageRow'.
-}
data Fields = Fields
    { requestId :: RequestId
    , session :: SessionId
    , agent :: Sender
    , time :: UTCTime
    -- ^ Whole milliseconds count: the store keeps the 24-character RFC 3339 profile.
    , model :: ModelId
    , source :: Source Effort
    , uncachedInput :: Natural
    -- ^ Input tokens neither read from nor written to the cache.
    , cacheRead :: Natural
    , cacheWrite :: CacheWrite
    , output :: Natural
    -- ^ Reasoning included, as semconv counts it.
    }
    deriving stock (Eq, Show)

instance HasField "requestId" UsageRow RequestId where
    getField (Checked row) = row.requestId

instance HasField "session" UsageRow SessionId where
    getField (Checked row) = row.session

instance HasField "agent" UsageRow Sender where
    getField (Checked row) = row.agent

instance HasField "time" UsageRow UTCTime where
    getField (Checked row) = row.time

instance HasField "model" UsageRow ModelId where
    getField (Checked row) = row.model

instance HasField "source" UsageRow (Source Effort) where
    getField (Checked row) = row.source

instance HasField "uncachedInput" UsageRow Natural where
    getField (Checked row) = row.uncachedInput

instance HasField "cacheRead" UsageRow Natural where
    getField (Checked row) = row.cacheRead

instance HasField "cacheWrite" UsageRow CacheWrite where
    getField (Checked row) = row.cacheWrite

instance HasField "output" UsageRow Natural where
    getField (Checked row) = row.output

{- | Which agent of the session sent a request: its lead, or a subagent and
the agent that spawned it, when known. An agent never spawned itself: built
only by 'parseUsageRow', and matched through the read-only patterns 'Lead'
and 'Subagent'.
-}
data Sender
    = SentByLead
    | SentBySubagent AgentId (Maybe AgentId)
    deriving stock (Eq, Show)

pattern Lead :: Sender
pattern Lead <- SentByLead

pattern Subagent :: AgentId -> Maybe AgentId -> Sender
pattern Subagent agent parent <- SentBySubagent agent parent

{-# COMPLETE Lead, Subagent #-}

{- | Where the counts come from, with what that source reports beside them:
OTel sends the effort and no reasoning, a Claude Code hook both, an OpenCode
plugin the reasoning and no effort. Each is none when the request carried none.
-}
data Source effort
    = Otel (Maybe effort)
    | Hook (Maybe effort) (Maybe Natural)
    | Plugin (Maybe Natural)
    deriving stock (Eq, Show, Functor, Foldable, Traversable)

{- | The input tokens written to the cache: split by lifetime when the
source's 5-minute and 1-hour counts add up to the total, else the total
alone. The split is our deviation from semconv, which has one count.
-}
data CacheWrite
    = Unsplit Natural
    | Split {fiveMinutes :: Natural, oneHour :: Natural}
    deriving stock (Eq, Show)

-- | The provider's id of one request, never empty: OTel's @request_id@, a transcript's @requestId@.
newtype RequestId = RequestId Text
    deriving stock (Eq, Ord, Show)

requestIdText :: RequestId -> Text
requestIdText (RequestId raw) = raw

-- | The effort level a request named, never empty. Free text, so a new level never drops a row.
newtype Effort = Effort Text
    deriving stock (Eq, Show)

effortText :: Effort -> Text
effortText (Effort raw) = raw

{- | A request's counts in semconv's totals, as a source's normalization
hands them over, before 'parseUsageRow' checks them.
-}
data Raw = Raw
    { requestId :: Text
    , session :: Text
    , agent :: Maybe Text
    , parentAgent :: Maybe Text
    , time :: UTCTime
    , model :: Text
    , source :: Source Text
    , input :: Natural
    -- ^ Every input token, the cache's included.
    , cacheRead :: Natural
    , cacheWrite :: Natural
    , cacheWrite5m :: Maybe Natural
    , cacheWrite1h :: Maybe Natural
    , output :: Natural
    -- ^ Reasoning included.
    }
    deriving stock (Eq, Show)

{- | One request's counts as its harness reported them, in the harness's own
token kinds: 'normalized' turns them into semconv's. The source says whose:
OTel and a hook are Claude Code's, a plugin OpenCode's.
-}
data Reported = Reported
    { requestId :: Text
    , time :: UTCTime
    , model :: Text
    , source :: Source Text
    , input :: Natural
    -- ^ The input neither read from nor written to the cache.
    , cacheRead :: Natural
    , cacheWrite :: Natural
    , cacheWrite5m :: Maybe Natural
    , cacheWrite1h :: Maybe Natural
    , output :: Natural
    -- ^ Claude Code's holds the reasoning, OpenCode's leaves it out.
    }
    deriving stock (Eq, Show)

{- | A request's counts in semconv's kinds, as this agent of the session
made it, its parent agent unknown. Claude Code (Anthropic's usage) and OpenCode both leave
the cache's reads and writes out of the input, so they are added back.
Claude Code's output already holds the thinking; OpenCode's leaves the
reasoning out, so it is added back.
-}
normalized :: SessionId -> Key -> Reported -> Raw
normalized (SessionId session) key reported =
    Raw
        { requestId = reported.requestId
        , session
        , agent = case key of
            Main -> Nothing
            AgentKey agent -> Just agent.agentIdText
        , parentAgent = Nothing
        , time = reported.time
        , model = reported.model
        , source = reported.source
        , input = reported.input + reported.cacheRead + reported.cacheWrite
        , cacheRead = reported.cacheRead
        , cacheWrite = reported.cacheWrite
        , cacheWrite5m = reported.cacheWrite5m
        , cacheWrite1h = reported.cacheWrite1h
        , output = case reported.source of
            Otel _ -> reported.output
            Hook _ _ -> reported.output
            Plugin reasoning -> reported.output + sum reasoning
        }

-- | Claude Code's OpenTelemetry log event of one request's counts (@claude_code.api_request@).
claudeCodeRequestEvent :: Text
claudeCodeRequestEvent = "claude_code.api_request"

-- | The OpenCode plugin event that carries one message's tokens.
openCodeMessageEvent :: Text
openCodeMessageEvent = "message.updated"

-- | Why a request's counts make no row.
data UsageError
    = Empty TextField
    | -- | The time has no 24-character RFC 3339 spelling: a leap second or a year past 9999.
      TimeOutOfProfile UTCTime
    | -- | The session's lead has a parent agent: no agent spawned it.
      LeadWithParent
    | -- | The agent is its own parent.
      OwnParent
    | -- | The cache's reads and writes exceed the input they are part of.
      CacheOverInput
    | -- | The reasoning exceeds the output it is part of.
      ReasoningOverOutput
    | -- | A total past a SQLite INTEGER.
      TooLarge
    deriving stock (Eq, Show)

-- | The text fields that must not be empty.
data TextField
    = RequestIdField
    | SessionField
    | AgentField
    | ParentAgentField
    | ModelField
    | EffortField
    deriving stock (Eq, Show)

{- | The row of these counts, or why there is none. A cache-write split whose
parts do not add up to the total, or with a part missing, is dropped: the
total stays.
-}
parseUsageRow :: Raw -> Either UsageError UsageRow
parseUsageRow raw = do
    requestId <- nonEmpty RequestIdField (Just . RequestId) raw.requestId
    session <- nonEmpty SessionField parseSessionId raw.session
    agent <- traverse (nonEmpty AgentField (Just . AgentId)) raw.agent
    parentAgent <-
        traverse (nonEmpty ParentAgentField (Just . AgentId)) raw.parentAgent
    sender <- senderOf agent parentAgent
    model <- nonEmpty ModelField parseModelId raw.model
    source <- traverse (nonEmpty EffortField (Just . Effort)) raw.source
    time <- maybe (Left (TimeOutOfProfile raw.time)) Right (inProfile raw.time)
    cached <- fitting CacheOverInput (raw.cacheRead + raw.cacheWrite) raw.input
    _ <- fitting ReasoningOverOutput (sum (reasoningOf source)) raw.output
    _ <- fitting TooLarge raw.input int64Max
    _ <- fitting TooLarge raw.output int64Max
    pure . Checked $
        Fields
            { requestId
            , session
            , agent = sender
            , time
            , model
            , source
            , uncachedInput = raw.input - cached
            , cacheRead = raw.cacheRead
            , cacheWrite = cacheWriteOf raw.cacheWrite raw.cacheWrite5m raw.cacheWrite1h
            , output = raw.output
            }
  where
    nonEmpty field parse text =
        maybe
            (Left (Empty field))
            Right
            (if Text.null text then Nothing else parse text)
    -- A time keeps its own value: the store's text drops what is past the millisecond.
    inProfile t = t <$ parseTimeText (timeText t)
    fitting refusal part whole = if part <= whole then Right part else Left refusal
    int64Max = fromIntegral (maxBound :: Int64)

senderOf :: Maybe AgentId -> Maybe AgentId -> Either UsageError Sender
senderOf = \cases
    Nothing Nothing -> Right SentByLead
    Nothing (Just _) -> Left LeadWithParent
    (Just agent) parent
        | parent == Just agent -> Left OwnParent
        | otherwise -> Right (SentBySubagent agent parent)

cacheWriteOf :: Natural -> Maybe Natural -> Maybe Natural -> CacheWrite
cacheWriteOf total = \cases
    (Just fiveMinutes) (Just oneHour) | fiveMinutes + oneHour == total -> Split {fiveMinutes, oneHour}
    _ _ -> Unsplit total

-- | Every input token, the cache's reads and writes included.
inputTokens :: UsageRow -> Natural
inputTokens row = row.uncachedInput + row.cacheRead + cacheWriteTokens row.cacheWrite

cacheWriteTokens :: CacheWrite -> Natural
cacheWriteTokens = \case
    Unsplit total -> total
    Split {fiveMinutes, oneHour} -> fiveMinutes + oneHour

-- | The reasoning tokens the source reported, part of the output: none from OTel.
reasoningTokens :: UsageRow -> Maybe Natural
reasoningTokens row = reasoningOf row.source

reasoningOf :: Source effort -> Maybe Natural
reasoningOf = \case
    Otel _ -> Nothing
    Hook _ reasoning -> reasoning
    Plugin reasoning -> reasoning

{- | What one OTLP logs export request held: the row of each Claude Code
request it carried, and how many of those made no row.
-}
data OtlpUsage = OtlpUsage {rows :: [UsageRow], rejected :: Natural}
    deriving stock (Eq, Show)

-- | Why a body is no OTLP/HTTP JSON logs export request at all, in aeson's words.
newtype EnvelopeError = EnvelopeError Text
    deriving stock (Eq, Show)

envelopeErrorText :: EnvelopeError -> Text
envelopeErrorText (EnvelopeError message) = message

{- | The rows of the Claude Code requests in an OTLP/HTTP JSON logs export
request (@ExportLogsServiceRequest@). Every other record is skipped and
unknown fields are ignored, as OTLP says. Each request record is decoded
alone: a bad one is counted in 'rejected' and never fails the batch. Only a
body that is no such request is an 'EnvelopeError'.
-}
decodeOtlpLogs :: Lazy.ByteString -> Either EnvelopeError OtlpUsage
decodeOtlpLogs body =
    bimap
        (EnvelopeError . Text.pack)
        (tally . map recordOf)
        (eitherDecode body >>= parseEither logRecords)

-- | What one log record is to the @usage@ table.
data LogRecord = OtherEvent | Rejected | Row UsageRow

tally :: [LogRecord] -> OtlpUsage
tally = foldr add OtlpUsage {rows = [], rejected = 0}
  where
    add = \case
        OtherEvent -> id
        Rejected -> \decoded -> decoded {rejected = decoded.rejected + 1}
        Row row -> \decoded -> decoded {rows = row : decoded.rows}

-- | Every log record of the request, across its resources and scopes. An absent or null list holds none.
logRecords :: Value -> Parser [Object]
logRecords = withObject "ExportLogsServiceRequest" $ \request -> do
    resources <- listed "resourceLogs" request
    scopes <-
        concat <$> traverse (withObject "ResourceLogs" (listed "scopeLogs")) resources
    records <-
        concat <$> traverse (withObject "ScopeLogs" (listed "logRecords")) scopes
    traverse (withObject "LogRecord" pure) records

listed :: Aeson.Key -> Object -> Parser [Value]
listed key object = fromMaybe [] <$> object .:? key

{- | Claude Code names its event in the record's body, not in OTLP 1.5's
@eventName@: a Claude Code quirk, so the body is what is matched.
-}
recordOf :: Object -> LogRecord
recordOf record = case parseMaybe ((.: "body") >=> stringValue) record of
    Just event
        | event == claudeCodeRequestEvent ->
            maybe
                Rejected
                Row
                (parseMaybe requestRaw record >>= either (const Nothing) Just . parseUsageRow)
    _ -> OtherEvent

-- | A @claude_code.api_request@ record's counts, its parent agent the one Claude Code names.
requestRaw :: Object -> Parser Raw
requestRaw record = do
    pairs <- listed "attributes" record >>= traverse attribute
    let attributes = Map.fromList pairs
        required :: (Value -> Parser a) -> Text -> Parser a
        required parse key =
            maybe
                (fail ("no attribute " <> Text.unpack key))
                parse
                (Map.lookup key attributes)
        optional :: (Value -> Parser a) -> Text -> Parser (Maybe a)
        optional parse key = traverse parse (Map.lookup key attributes)
    session <- required stringValue "session.id"
    agent <- optional stringValue "agent_id"
    parentAgent <- optional stringValue "parent_agent_id"
    effort <- optional stringValue "effort"
    reported <-
        Reported
            <$> required stringValue "request_id"
            <*> requestTime record (optional stringValue "event.timestamp")
            <*> required stringValue "model"
            <*> pure (Otel effort)
            <*> required count "input_tokens"
            <*> required count "cache_read_tokens"
            <*> required count "cache_creation_tokens"
            <*> optional count "cache_creation_5m_tokens"
            <*> optional count "cache_creation_1h_tokens"
            <*> required count "output_tokens"
    pure
        (normalized (SessionId session) (maybe Main (AgentKey . AgentId) agent) reported)
            { parentAgent
            }
  where
    attribute = withObject "KeyValue" $ \pair -> (,) <$> pair .: "key" <*> pair .: "value"

{- | When the request was made: Claude Code's own @event.timestamp@, else the
record's time, else the time it was observed. A zero time is unknown, as
OTLP says.
-}
requestTime :: Object -> Parser (Maybe Text) -> Parser UTCTime
requestTime record timestamp = do
    stamped <- timestamp >>= traverse (iso8601ParseM . Text.unpack)
    timed <- nanoseconds "timeUnixNano"
    observed <- nanoseconds "observedTimeUnixNano"
    maybe (fail "no time") pure (stamped <|> timed <|> observed)
  where
    nanoseconds key = (>>= known) <$> (record .:? key >>= traverse int64)
    known = \case
        0 -> Nothing
        n ->
            Just (posixSecondsToUTCTime (fromRational (toInteger n % (10 ^ (9 :: Int)))))

stringValue :: Value -> Parser Text
stringValue = withObject "AnyValue" (.: "stringValue")

count :: Value -> Parser Natural
count = withObject "AnyValue" $ \value -> do
    n <- value .: "intValue" >>= int64
    if n < 0 then fail "a negative count" else pure (fromIntegral n)

{- | OTLP JSON spells an int64 as a decimal string or a JSON number. A string
past 20 digits is refused unread: decimal parses an unbounded Integer, and
millions of digits would pin a core before the Int64 bound refuses them.
-}
int64 :: Value -> Parser Int64
int64 = \case
    String spelled
        | Text.length (Text.dropWhile (`elem` ['-', '+']) spelled) > 20 ->
            fail "an int64 of over 20 digits"
        | Right (n, "") <- Text.Read.signed Text.Read.decimal spelled ->
            parseJSON (Number (fromInteger n))
    value -> parseJSON value
