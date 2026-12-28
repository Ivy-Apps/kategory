{- | What one REST response means to the poster, and how long it waits
before it tries a write again. Pure: the shell posts and sleeps, this
decides.

The wait order is GitHub's (REST API best practices, rate limits): the
Retry-After header, else the rate limit's reset when none remain, else at
least a minute, growing with each failure. A wait is given up, never
clamped: a shorter one would only meet the same limit again.
-}
module Processes.Poster.Logic.Wait (
    Class (..),
    classify,
    Hint (..),
    Deadline (..),
    deadlineMargin,
    Failures,
    oneFailure,
    failedAgain,
    maxTries,
    maxServerWait,
    Wait (..),
    Reason (..),
    Stopped (..),
    next,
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
    addUTCTime,
    defaultTimeLocale,
    diffUTCTime,
    parseTimeM,
 )
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Numeric.Natural (Natural)
import Shared.Backoff (Backoff (..), Fraction, delay)
import Shared.Github.Rest (Headers, RestResponse (..), RestResult (..), header)
import Shared.Stored.HttpStatus (HttpStatus (statusCode))

-- | What a write's response means for the poster.
data Class
    = -- | Done: 2xx.
      Ok RestResponse
    | -- | Throttled: wait, then try the same write again.
      RateLimited Hint
    | -- | A comment's anchor is not in the diff: the write needs splitting.
      Unresolvable RestResponse
    | -- | No answer or a server error: the write may have landed, so re-list first.
      Unknown Hint
    | -- | Refused for good: stop.
      Failed RestResponse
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

{- | The response's class: rate limit signals first, as GitHub sends a
secondary limit as a 403 or a 422 ("was submitted too quickly").
-}
classify :: RestResult -> Class
classify = \case
    RestTimeout -> Unknown NoHint
    RestFailed _ -> Unknown NoHint
    Responded response -> classifyResponse response

classifyResponse :: RestResponse -> Class
classifyResponse response
    | code >= 200 && code < 300 = Ok response
    | code == 429 || (code `elem` [403, 422] && throttled) =
        RateLimited (hint response.headers)
    | code == 422 && says "could not be resolved" = Unresolvable response
    | code >= 500 = Unknown (hint response.headers)
    | otherwise = Failed response
  where
    code = response.status.statusCode
    throttled =
        noneRemaining response.headers
            || isJust (header "retry-after" response.headers)
            || says "rate limit"
            || says "too quickly"
    says phrase = phrase `Text.isInfixOf` Text.toLower (decodeUtf8Lenient response.body)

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

-- | When the poster must stop waiting: the job's end, as @--deadline@ says.
newtype Deadline = Deadline UTCTime
    deriving stock (Eq, Show)

{- | No wait ends later than this before the deadline: the minute left is
for the last write and, on a give-up, part 1's summary.
-}
deadlineMargin :: NominalDiffTime
deadlineMargin = 60

-- | How many tries of one write failed in a row, from 1.
newtype Failures = Failures Natural
    deriving stock (Eq, Show)

oneFailure :: Failures
oneFailure = Failures 1

failedAgain :: Failures -> Failures
failedAgain (Failures n) = Failures (n + 1)

-- | The most tries of one write: the one that fails this many gives up.
maxTries :: Natural
maxTries = 6

-- | The longest wait the poster accepts from the server, and the most a backoff waits.
maxServerWait :: NominalDiffTime
maxServerWait = 15 * 60

data Wait = Wait NominalDiffTime | GiveUp Reason
    deriving stock (Eq, Show)

data Reason
    = OutOfTries
    | -- | The server asked for a longer wait than 'maxServerWait'.
      ServerWaitTooLong NominalDiffTime
    | -- | The wait would end past the deadline less its margin.
      PastDeadline NominalDiffTime
    deriving stock (Eq, Show)

-- | Why the poster stopped short.
data Stopped
    = -- | A write was throttled or unanswered for too long.
      WaitedOut Reason
    | -- | A list failed until its tries or the deadline ran out: why the last one failed.
      Unlisted Text Reason
    | -- | A write was refused for good: GitHub's answer.
      Refused RestResponse
    deriving stock (Eq, Show)

{- | The wait after a write failed, as of @now@, with @share@ the backoff's
randomness.
-}
next :: Deadline -> UTCTime -> Fraction -> Failures -> Hint -> Wait
next (Deadline deadline) now share (Failures failed) given
    | failed >= maxTries = GiveUp OutOfTries
    | otherwise = case serverWait now given of
        Just wait
            | wait > maxServerWait -> GiveUp (ServerWaitTooLong wait)
            | otherwise -> beforeDeadline wait
        Nothing -> beforeDeadline (backoff (failed - 1) share)
  where
    beforeDeadline wait
        | addUTCTime wait now > addUTCTime (negate deadlineMargin) deadline =
            GiveUp (PastDeadline wait)
        | otherwise = Wait wait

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

{- | At least a minute, then full jitter up to 14 minutes more, so a backoff
stays within 'maxServerWait'.
-}
backoff :: Natural -> Fraction -> NominalDiffTime
backoff attempt share = 60 + delay Backoff {base = 60, cap = maxServerWait - 60} attempt share
