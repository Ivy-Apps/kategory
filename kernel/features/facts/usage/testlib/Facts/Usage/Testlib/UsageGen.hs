-- | Generators of a request's counts: each one 'parseUsageRow' takes.
module Facts.Usage.Testlib.UsageGen (genRaw, genReported, genUsageRow) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Facts.Usage.Data.Stored.Usage (
    Raw (..),
    Reported (..),
    Source (..),
    UsageRow,
    parseUsageRow,
 )
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Testlib.IdGen (genTime)

{- | Counts semconv's way, each part within its total; a cache-write split
that adds up, one that does not, or none.
-}
genRaw :: Gen Raw
genRaw = do
    cacheRead <- count
    (cacheWrite, cacheWrite5m, cacheWrite1h) <- genCacheWrite
    uncached <- count
    reasoning <- count
    answer <- count
    reported <- Gen.bool
    let reasoned = if reported then Just reasoning else Nothing
    source <-
        Gen.choice
            [ Otel <$> Gen.maybe effort
            , (`Hook` reasoned) <$> Gen.maybe effort
            , pure (Plugin reasoned)
            ]
    (agent, parentAgent) <- Gen.element agents
    Raw
        <$> Gen.element ["req_011CVabc", "req_011CVdef", "req_011CVghi"]
        <*> Gen.element ["session-1", "session-2"]
        <*> pure agent
        <*> pure parentAgent
        <*> genTime
        <*> Gen.element ["claude-opus-4-5", "claude-sonnet-4-5"]
        <*> pure source
        <*> pure (uncached + cacheRead + cacheWrite)
        <*> pure cacheRead
        <*> pure cacheWrite
        <*> pure cacheWrite5m
        <*> pure cacheWrite1h
        <*> pure (answer + fromMaybe 0 reasoned)
  where
    -- The lead, which has no parent, or a subagent with no parent known or another agent as its parent.
    agents :: [(Maybe Text, Maybe Text)]
    agents =
        [ (Nothing, Nothing)
        , (Just "a0123456789abcdef", Nothing)
        , (Just "a0123456789abcdef", Just "afedcba9876543210")
        , (Just "afedcba9876543210", Just "a0123456789abcdef")
        ]

{- | Counts as a harness reports them: a hook's Claude Code counts, its
thinking within its output, or a plugin's OpenCode counts, its reasoning
apart from its output; a cache-write split that adds up, one that does not,
or none.
-}
genReported :: Gen Reported
genReported = do
    (cacheWrite, cacheWrite5m, cacheWrite1h) <- genCacheWrite
    answer <- count
    reasoning <- Gen.maybe count
    source <-
        Gen.choice
            [ (`Hook` fmap (min answer) reasoning) <$> Gen.maybe effort
            , pure (Plugin reasoning)
            ]
    Reported
        <$> Gen.element ["req_011CVabc", "msg_01"]
        <*> genTime
        <*> Gen.element ["claude-opus-4-5", "gpt-5"]
        <*> pure source
        <*> count
        <*> count
        <*> pure cacheWrite
        <*> pure cacheWrite5m
        <*> pure cacheWrite1h
        <*> pure answer

{- | A cache-write total and its 5-minute and 1-hour split: one that adds up,
one a token short of the total, or one missing its 5-minute part.
-}
genCacheWrite :: Gen (Natural, Maybe Natural, Maybe Natural)
genCacheWrite = do
    fiveMinutes <- count
    oneHour <- count
    Gen.element
        [ (fiveMinutes + oneHour, Just fiveMinutes, Just oneHour)
        , (fiveMinutes + oneHour + 1, Just fiveMinutes, Just oneHour)
        , (fiveMinutes + oneHour, Nothing, Just oneHour)
        ]

count :: Gen Natural
count = Gen.integral (Range.linear 0 200000)

effort :: Gen Text
effort = Gen.element ["low", "medium", "high", "xhigh", "max"]

-- | A row 'parseUsageRow' made of a 'genRaw'.
genUsageRow :: Gen UsageRow
genUsageRow = Gen.mapMaybe (either (const Nothing) Just . parseUsageRow) genRaw
