-- | Generators of a request's counts: each one 'parseUsageRow' takes.
module State.Protocol.UsageGen (genRaw, genReported, genUsageRow) where

import Data.Text (Text)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Protocol.Usage (
    Raw (..),
    Reported (..),
    Source (..),
    UsageRow,
    parseUsageRow,
 )
import State.Run.EventGen (genTime)

{- | Counts semconv's way, each part within its total; a cache-write split
that adds up, one that does not, or none.
-}
genRaw :: Gen Raw
genRaw = do
    cacheRead <- count
    cacheWrite5m <- count
    cacheWrite1h <- count
    split <- Gen.element [Whole, Off, Missing]
    uncached <- count
    reasoning <- count
    answer <- count
    reported <- Gen.bool
    let cacheWrite = cacheWrite5m + cacheWrite1h + (if split == Off then 1 else 0)
        reasoned = if reported then Just reasoning else Nothing
    source <-
        Gen.choice
            [ Otel <$> Gen.maybe effort
            , (`Hook` reasoned) <$> Gen.maybe effort
            , pure (Plugin reasoned)
            ]
    Raw
        <$> Gen.element ["req_011CVabc", "req_011CVdef", "req_011CVghi"]
        <*> Gen.element ["session-1", "session-2"]
        <*> Gen.maybe agentId
        <*> Gen.maybe agentId
        <*> genTime
        <*> Gen.element ["claude-opus-4-5", "claude-sonnet-4-5"]
        <*> pure source
        <*> pure (uncached + cacheRead + cacheWrite)
        <*> pure cacheRead
        <*> pure cacheWrite
        <*> pure (if split == Missing then Nothing else Just cacheWrite5m)
        <*> pure (Just cacheWrite1h)
        <*> pure (answer + if reported then reasoning else 0)
  where
    agentId :: Gen Text
    agentId = Gen.element ["a0123456789abcdef", "afedcba9876543210"]

{- | Counts as a harness reports them: a hook's Claude Code counts, its
thinking within its output, or a plugin's OpenCode counts, its reasoning
apart from its output; a cache-write split that adds up, one that does not,
or none.
-}
genReported :: Gen Reported
genReported = do
    cacheWrite5m <- count
    cacheWrite1h <- count
    split <- Gen.element [Whole, Off, Missing]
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
        <*> pure (cacheWrite5m + cacheWrite1h + (if split == Off then 1 else 0))
        <*> pure (if split == Missing then Nothing else Just cacheWrite5m)
        <*> pure (Just cacheWrite1h)
        <*> pure answer

count :: Gen Natural
count = Gen.integral (Range.linear 0 200000)

effort :: Gen Text
effort = Gen.element ["low", "medium", "high", "xhigh", "max"]

data Split = Whole | Off | Missing
    deriving stock (Eq)

-- | A row 'parseUsageRow' made of a 'genRaw'.
genUsageRow :: Gen UsageRow
genUsageRow = Gen.mapMaybe (either (const Nothing) Just . parseUsageRow) genRaw
