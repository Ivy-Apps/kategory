{- | Claude Code's telemetry, OTLP/HTTP JSON, read into usage rows. A wire
format it posts, not the run log's JSON.
-}
module Facts.Usage.Data.Stored.Codec (decodeOtlpLogs) where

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
import Data.List (genericLength)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ratio ((%))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Text.Read
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Facts.Usage.Data.Stored.Usage (
    EnvelopeError (..),
    OtlpUsage (..),
    Raw (..),
    Reported (Reported),
    Source (Otel),
    UsageRow,
    claudeCodeRequestEvent,
    normalized,
    parseUsageRow,
 )
import Numeric.Natural (Natural)
import Shared.Stored.Id (AgentId (..), Key (..), SessionId (..))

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
tally records =
    OtlpUsage
        { rows = [row | Row row <- records]
        , rejected = genericLength [() | Rejected <- records]
        }

-- | Every log record of the request, across its resources and scopes. An absent or null list holds none.
logRecords :: Value -> Parser [Object]
logRecords =
    withObject "ExportLogsServiceRequest" $
        listed "resourceLogs"
            >=> eachListed "ResourceLogs" "scopeLogs"
            >=> eachListed "ScopeLogs" "logRecords"
            >=> traverse (withObject "LogRecord" pure)
  where
    eachListed name key = fmap concat . traverse (withObject name (listed key))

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
