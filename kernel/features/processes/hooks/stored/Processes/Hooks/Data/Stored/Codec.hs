-- | The JSON of a watchdog wait, which the hooks and the log spell alike.
module Processes.Hooks.Data.Stored.Codec (
    watchdogWaitData,
    watchdogWaitOf,
) where

import Data.Aeson (Object, (.:), (.=))
import Data.Aeson.Types (Parser, Series)
import Processes.Hooks.Data.Stored.Observation (
    Attempts (..),
    WatchdogWait (..),
    parseAttempts,
    watchdogWait,
 )
import Shared.Stored.Codec (ijsonNatural)
import Shared.Stored.HttpStatus (HttpStatus (statusCode), parseHttpStatus)
import Shared.Stored.Words (parseTimeText, timeText)

{- | A watchdog wait: its times RFC 3339 UTC to the millisecond ('timeText'),
its status OpenTelemetry's @http.response.status_code@.
-}
watchdogWaitData :: WatchdogWait -> Series
watchdogWaitData wait =
    "start_time" .= timeText wait.start
        <> "end_time" .= timeText wait.end
        <> "attempts" .= wait.attempts.attemptCount
        <> "http_response_status_code" .= wait.status.statusCode

-- | A watchdog wait from the hook's @waits@ or the log's payload.
watchdogWaitOf :: Object -> Parser WatchdogWait
watchdogWaitOf obj = do
    from <- timeAt "start_time"
    to <- timeAt "end_time"
    tries <- countAt "attempts" >>= orFail "no attempt" . parseAttempts
    got <-
        countAt "http_response_status_code"
            >>= orFail "no HTTP status code" . parseHttpStatus
    orFail "a watchdog wait ends before it starts" (watchdogWait from to tries got)
  where
    timeAt key = obj .: key >>= \raw -> orFail ("no time " <> show raw) (parseTimeText raw)
    countAt key = obj .: key >>= ijsonNatural
    orFail why = maybe (fail why) pure
