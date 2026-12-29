{- | One row of @usage@, flat as SQL holds it: one model request's token
counts from one source, text and integers, a 'Maybe' for each nullable column.
What a row means is "Facts.Usage.Data.Stored.Usage"'s; "App.Effects.Log" maps one to a
row. Beside it the table's DDL, its
append-only triggers and a row's 'Insert'.
-}
module Facts.Usage.View.Row (UsageTableRow (..), table, triggers, usageInsert) where

import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Engine.Store.Table (
    Insert (..),
    OnConflict (..),
    Table,
    Value (..),
    appendOnly,
    nullable,
    strictTable,
    uniqueOn,
 )

-- | Each field is its column's, by the same name in camel case.
data UsageTableRow = UsageTableRow
    { source :: Text
    , requestId :: Text
    , sessionId :: Text
    , agentId :: Maybe Text
    , parentAgentId :: Maybe Text
    , time :: Text
    , model :: Text
    , effort :: Maybe Text
    , inputTokens :: Int64
    , cacheReadInputTokens :: Int64
    , cacheWriteInputTokens :: Int64
    , cacheWrite5mInputTokens :: Maybe Int64
    , cacheWrite1hInputTokens :: Maybe Int64
    , outputTokens :: Int64
    , reasoningOutputTokens :: Maybe Int64
    }
    deriving stock (Eq, Show)

table :: Table
table =
    uniqueOn "usage_request_id_source_key" ["request_id", "source"] $
        strictTable
            "usage"
            [ "  -- One model request's token counts, as one source reported them. Append-only."
            , "  -- Token kinds follow the OpenTelemetry GenAI semantic conventions: input includes"
            , "  -- the cache's reads and writes, output includes the reasoning."
            , ""
            , "  -- Who reported the counts: the OTel listener, a Claude Code hook or an OpenCode plugin."
            , "  source                      TEXT    NOT NULL"
            , "                              CONSTRAINT usage_source_known CHECK (source IN ('otel', 'hook', 'plugin')),"
            , "  -- The provider's id of the request: OTel request_id, a transcript's requestId."
            , "  request_id                  TEXT    NOT NULL"
            , "                              CONSTRAINT usage_request_id_not_empty CHECK (request_id <> ''),"
            , "  -- The harness session that sent the request."
            , "  session_id                  TEXT    NOT NULL"
            , "                              CONSTRAINT usage_session_id_not_empty CHECK (session_id <> ''),"
            , "  -- The harness agent that sent it. Optional: the session's lead has none."
            , "  agent_id                    TEXT"
            , "                              CONSTRAINT usage_agent_id_not_empty CHECK (agent_id IS NOT ''),"
            , "  -- The agent that spawned that agent. Optional: none known, and the lead has none."
            , "  parent_agent_id             TEXT"
            , "                              CONSTRAINT usage_parent_agent_id_not_empty CHECK (parent_agent_id IS NOT ''),"
            , "  -- When the request ran, as its source tells."
            , "  -- RFC 3339 profile: UTC, uppercase T and Z, exactly 3 fraction digits. Text order is time order."
            , "  time                        TEXT    NOT NULL"
            , "                              CONSTRAINT usage_time_format CHECK ("
            , "                                length(time) = 24"
            , "                                AND time IS strftime('%Y-%m-%dT%H:%M:%fZ', time, '+0 seconds')),"
            , "  -- The model that answered."
            , "  model                       TEXT    NOT NULL"
            , "                              CONSTRAINT usage_model_not_empty CHECK (model <> ''),"
            , "  -- The effort level the request named. Optional: none sent. An OpenCode plugin sends none."
            , "  -- Open text on purpose: a new level never drops a row."
            , "  effort                      TEXT"
            , "                              CONSTRAINT usage_effort_not_empty CHECK (effort IS NOT '')"
            , "                              CONSTRAINT usage_effort_not_plugin CHECK (source <> 'plugin' OR effort IS NULL),"
            , "  -- Every input token, the cache's reads and writes included."
            , "  input_tokens                INTEGER NOT NULL"
            , "                              CONSTRAINT usage_input_tokens_not_negative CHECK (input_tokens >= 0),"
            , "  cache_read_input_tokens     INTEGER NOT NULL"
            , "                              CONSTRAINT usage_cache_read_input_tokens_not_negative CHECK (cache_read_input_tokens >= 0),"
            , "  cache_write_input_tokens    INTEGER NOT NULL"
            , "                              CONSTRAINT usage_cache_write_input_tokens_not_negative CHECK (cache_write_input_tokens >= 0),"
            , "  -- The cache writes by lifetime: our deviation from semconv, which has one count."
            , "  -- Optional, both or neither: the source's split is kept only when it adds up to the total."
            , "  cache_write_5m_input_tokens INTEGER"
            , "                              CONSTRAINT usage_cache_write_5m_input_tokens_not_negative CHECK (cache_write_5m_input_tokens >= 0),"
            , "  cache_write_1h_input_tokens INTEGER"
            , "                              CONSTRAINT usage_cache_write_1h_input_tokens_not_negative CHECK (cache_write_1h_input_tokens >= 0),"
            , "  -- Every output token, the reasoning included."
            , "  output_tokens               INTEGER NOT NULL"
            , "                              CONSTRAINT usage_output_tokens_not_negative CHECK (output_tokens >= 0),"
            , "  -- Optional: the source did not report it. OTel never does."
            , "  reasoning_output_tokens     INTEGER"
            , "                              CONSTRAINT usage_reasoning_output_tokens_not_negative CHECK (reasoning_output_tokens >= 0)"
            , "                              CONSTRAINT usage_reasoning_not_otel CHECK (source <> 'otel' OR reasoning_output_tokens IS NULL),"
            , "  CONSTRAINT usage_lead_has_no_parent CHECK (agent_id IS NOT NULL OR parent_agent_id IS NULL),"
            , "  CONSTRAINT usage_parent_not_self CHECK (agent_id <> parent_agent_id),"
            , "  CONSTRAINT usage_cache_within_input"
            , "    CHECK (cache_read_input_tokens + cache_write_input_tokens <= input_tokens),"
            , "  -- A NULL operand passes a CHECK, so the split's sum and its being whole are two."
            , "  CONSTRAINT usage_cache_write_split_sums"
            , "    CHECK (cache_write_5m_input_tokens + cache_write_1h_input_tokens = cache_write_input_tokens),"
            , "  CONSTRAINT usage_cache_write_split_whole"
            , "    CHECK ((cache_write_5m_input_tokens IS NULL) = (cache_write_1h_input_tokens IS NULL)),"
            , "  CONSTRAINT usage_reasoning_within_output CHECK (reasoning_output_tokens <= output_tokens)"
            ]

triggers :: [Text]
triggers =
    -- Each reason sits in a SQL string literal: no quote in it.
    appendOnly
        table
        "the counts of a request never change"
        "the counts of a request are never deleted"

{- | A request already stored from this source is kept as it is: a hook
sends a transcript's requests again at each Stop. A row breaking a CHECK
still fails, which "Facts.Usage.Data.Stored.Usage"'s parse rules out.
-}
usageInsert :: UsageTableRow -> Insert
usageInsert row =
    Insert
        "usage"
        (DoNothing ("request_id" :| ["source"]))
        ( ("source", SqlText row.source)
            :| [ ("request_id", SqlText row.requestId)
               , ("session_id", SqlText row.sessionId)
               , ("agent_id", nullable SqlText row.agentId)
               , ("parent_agent_id", nullable SqlText row.parentAgentId)
               , ("time", SqlText row.time)
               , ("model", SqlText row.model)
               , ("effort", nullable SqlText row.effort)
               , ("input_tokens", SqlInteger row.inputTokens)
               , ("cache_read_input_tokens", SqlInteger row.cacheReadInputTokens)
               , ("cache_write_input_tokens", SqlInteger row.cacheWriteInputTokens)
               , ("cache_write_5m_input_tokens", nullable SqlInteger row.cacheWrite5mInputTokens)
               , ("cache_write_1h_input_tokens", nullable SqlInteger row.cacheWrite1hInputTokens)
               , ("output_tokens", SqlInteger row.outputTokens)
               , ("reasoning_output_tokens", nullable SqlInteger row.reasoningOutputTokens)
               ]
        )
