{- | One model request's token counts from one source, parsed into a row
the @usage@ table's CHECKs cannot refuse: a bad request is refused here, at
the boundary, so one batch never aborts on one bad item. Token kinds follow
the OpenTelemetry GenAI semantic conventions: input includes the cache reads
and writes, output includes the reasoning.
-}
module State.Protocol.Usage (
    UsageRow (
        requestId,
        session,
        agent,
        parentAgent,
        time,
        model,
        source,
        uncachedInput,
        cacheRead,
        cacheWrite,
        output
    ),
    Source (..),
    CacheWrite (..),
    RequestId,
    requestIdText,
    Effort,
    effortText,
    Raw (..),
    UsageError (..),
    TextField (..),
    parseUsageRow,
    inputTokens,
    cacheWriteTokens,
    reasoningTokens,
) where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Numeric.Natural (Natural)
import State.Run.Event (ModelId, SessionId, parseModelId, parseSessionId)
import State.Run.Id (AgentId (..))
import State.Show (parseTimeText, timeText)

{- | A request's counts as one source reported them. Built only by
'parseUsageRow': the output holds the reasoning the source carries, and every
count fits a SQLite INTEGER.
-}
data UsageRow = UsageRow
    { requestId :: RequestId
    , session :: SessionId
    , agent :: Maybe AgentId
    -- ^ None: the session's lead.
    , parentAgent :: Maybe AgentId
    -- ^ None: no parent agent known.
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

-- | Why a request's counts make no row.
data UsageError
    = Empty TextField
    | -- | The time has no 24-character RFC 3339 spelling: a leap second or a year past 9999.
      TimeOutOfProfile UTCTime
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
    model <- nonEmpty ModelField parseModelId raw.model
    source <- traverse (nonEmpty EffortField (Just . Effort)) raw.source
    time <- maybe (Left (TimeOutOfProfile raw.time)) Right (inProfile raw.time)
    cached <- fitting CacheOverInput (raw.cacheRead + raw.cacheWrite) raw.input
    _ <- fitting ReasoningOverOutput (sum (reasoningOf source)) raw.output
    _ <- fitting TooLarge raw.input int64Max
    _ <- fitting TooLarge raw.output int64Max
    pure
        UsageRow
            { requestId
            , session
            , agent
            , parentAgent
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
