{- | What GitHub's answer to one REST write means, and how long it asks a
client to wait. Pure: a caller posts, this reads the result.

The wait order is GitHub's (REST API best practices, rate limits): the
Retry-After header, else the rate limit's reset when none remain, else at
least a minute.
-}
module Shared.Github.Answer (
    NotDone (..),
    NoWord (..),
    classify,
    says,
    Hint (..),
    hintOf,
    serverWait,
    leastWait,
) where

import Control.Applicative ((<|>))
import Data.Foldable (asum)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.Read (decimal)
import Data.Time (
    NominalDiffTime,
    UTCTime,
    defaultTimeLocale,
    diffUTCTime,
    parseTimeM,
 )
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Shared.Github.Rest (Headers, RestResponse (..), RestResult (..), header)
import Shared.Stored.HttpStatus (HttpStatus (statusCode))

-- | Why a write is not done.
data NotDone
    = -- | Throttled: wait, then try the same write again.
      RateLimited Hint
    | -- | No answer or a server error: the write may have landed.
      Unknown NoWord
    | -- | Refused: the same write again gets the same answer.
      Failed RestResponse
    deriving stock (Eq, Show)

-- | What came in place of word on whether a write is done.
data NoWord
    = TimedOut
    | -- | No response, with gh's error.
      GhFailed Text
    | -- | A 5xx.
      ServerFailed RestResponse
    deriving stock (Eq, Show)

{- | How long the server asked a client to wait, as it said it, read
before the time it is measured from is known.
-}
data Hint
    = -- | Retry-After as delay-seconds.
      RetryIn NominalDiffTime
    | -- | Retry-After as an HTTP-date.
      RetryAt UTCTime
    | -- | No request left until x-ratelimit-reset.
      ResetAt UTCTime
    | NoHint
    deriving stock (Eq, Show)

{- | The response of a write that is done, a 2xx, or why it is not: rate limit
signals first, as GitHub sends a secondary limit as a 403 or a 422 ("was
submitted too quickly").
-}
classify :: RestResult -> Either NotDone RestResponse
classify = \case
    RestTimeout -> Left (Unknown TimedOut)
    RestFailed why -> Left (Unknown (GhFailed why))
    Responded response -> classifyResponse response

classifyResponse :: RestResponse -> Either NotDone RestResponse
classifyResponse response
    | code >= 200 && code < 300 = Right response
    | code == 429 || (code `elem` [403, 422] && throttled) =
        Left (RateLimited (hint response.headers))
    | code >= 500 = Left (Unknown (ServerFailed response))
    | otherwise = Left (Failed response)
  where
    code = response.status.statusCode
    throttled =
        noneRemaining response.headers
            || isJust (header "retry-after" response.headers)
            || says "rate limit" response
            || says "too quickly" response

-- | Whether the response's body holds this lower-case phrase, in any case.
says :: Text -> RestResponse -> Bool
says phrase response =
    phrase `Text.isInfixOf` Text.toLower (decodeUtf8Lenient response.body)

-- | How long the server asked a client to wait: only a response can.
hintOf :: NoWord -> Hint
hintOf = \case
    TimedOut -> NoHint
    GhFailed _ -> NoHint
    ServerFailed response -> hint response.headers

{- | Retry-After, else the reset when none remain. An invalid Retry-After is
skipped, as RFC 9110 s10.2.3 gives it no meaning.
-}
hint :: Headers -> Hint
hint fields = fromMaybe NoHint (retryAfter <|> reset)
  where
    retryAfter = header "retry-after" fields >>= parseRetryAfter
    reset
        | noneRemaining fields =
            ResetAt . posixSecondsToUTCTime . fromInteger
                <$> (header "x-ratelimit-reset" fields >>= digits)
        | otherwise = Nothing

noneRemaining :: Headers -> Bool
noneRemaining fields = header "x-ratelimit-remaining" fields == Just "0"

-- | Retry-After = HTTP-date / delay-seconds (RFC 9110 s10.2.3).
parseRetryAfter :: Text -> Maybe Hint
parseRetryAfter value = RetryIn . fromInteger <$> digits value <|> RetryAt <$> httpDate value

-- | 1*DIGIT.
digits :: Text -> Maybe Integer
digits value = case decimal value of
    Right (n, "") -> Just n
    _ -> Nothing

{- | The three HTTP-date forms (RFC 9110 s5.6.7): IMF-fixdate, then the
obsolete RFC 850 and asctime forms. RFC 850's two-digit year reads by the
time library's pivot (69-99 as 19xx), not the RFC's "more than 50 years
ahead is the past" rule: they differ only for 2069-2076, a date no server
sends as a retry time.
-}
httpDate :: Text -> Maybe UTCTime
httpDate value =
    asum
        [ parseTimeM False defaultTimeLocale format (Text.unpack value)
        | format <-
            [ "%a, %d %b %Y %H:%M:%S GMT"
            , "%A, %d-%b-%y %H:%M:%S GMT"
            , "%a %b %e %H:%M:%S %Y"
            ]
        ]

-- | The wait the server asked for, as of @now@; a time already past waits 0 s.
serverWait :: UTCTime -> Hint -> Maybe NominalDiffTime
serverWait now = \case
    RetryIn wait -> Just wait
    RetryAt time -> Just (untilThen time)
    -- The reset is whole seconds: a second more lets it pass.
    ResetAt time -> Just (untilThen time + 1)
    NoHint -> Nothing
  where
    untilThen time = max 0 (diffUTCTime time now)

-- | The least wait when the server names none, as GitHub asks.
leastWait :: NominalDiffTime
leastWait = 60
