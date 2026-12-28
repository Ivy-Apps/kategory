-- | A request's counts that 'Facts.Usage.Data.Stored.Usage.parseUsageRow' takes, for a spec to vary.
module Facts.Usage.Testlib.Fixtures (good) where

import Data.Time (UTCTime (..), fromGregorian)
import Facts.Usage.Data.Stored.Usage (Raw (..), Source (Hook))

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
