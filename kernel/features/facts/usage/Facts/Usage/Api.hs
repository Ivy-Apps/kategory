-- | The door of usage: the tokens each model request spent, as its source told them.
module Facts.Usage.Api (
    CacheWrite (..),
    EnvelopeError,
    OtlpUsage (..),
    Raw (..),
    Reported (..),
    Sender (..),
    Source (..),
    UsageRow,
    cacheWriteTokens,
    decodeOtlpLogs,
    effortText,
    envelopeErrorText,
    inputTokens,
    normalized,
    parseUsageRow,
    reasoningTokens,
    requestIdText,

    -- * Tables
    UsageTableRow (..),
    table,
    triggers,
    usageInsert,
) where

import Facts.Usage.Data.Stored.Codec (decodeOtlpLogs)
import Facts.Usage.Data.Stored.Usage (
    CacheWrite (..),
    EnvelopeError,
    OtlpUsage (..),
    Raw (..),
    Reported (..),
    Sender (..),
    Source (..),
    UsageRow,
    cacheWriteTokens,
    effortText,
    envelopeErrorText,
    inputTokens,
    normalized,
    parseUsageRow,
    reasoningTokens,
    requestIdText,
 )
import Facts.Usage.View.Row (UsageTableRow (..), table, triggers, usageInsert)
