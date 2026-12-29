{- | How long the poster waits before it tries a write again. Pure: the shell
posts and sleeps, this decides.

It waits as GitHub's answer asks ("Shared.Github.Answer"), else at least a
minute, growing with each failure. A wait is given up, never clamped: a
shorter one would only meet the same limit again.
-}
module Processes.Poster.Logic.Wait (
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

import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Numeric.Natural (Natural)
import Shared.Backoff (Backoff (..), Fraction, delay)
import Shared.Github.Answer (Hint, leastWait, serverWait)
import Shared.Github.Rest (RestResponse)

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

{- | At least a minute, then full jitter up to 14 minutes more, so a backoff
stays within 'maxServerWait'.
-}
backoff :: Natural -> Fraction -> NominalDiffTime
backoff attempt share =
    leastWait
        + delay Backoff {base = 60, cap = maxServerWait - leastWait} attempt share
