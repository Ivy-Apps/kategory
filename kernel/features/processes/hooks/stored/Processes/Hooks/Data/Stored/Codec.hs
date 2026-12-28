-- | The JSON of a watchdog wait, which the hooks and the log spell alike, and of a decision and a denial in the log.
module Processes.Hooks.Data.Stored.Codec (
    decisionData,
    decisionOf,
    denialData,
    denialOf,
    agentData,
    agentOf,
    watchdogWaitData,
    watchdogWaitOf,
) where

import Data.Aeson (Object, Value, (.:), (.:?), (.=))
import Data.Aeson.Encoding (Encoding, pair, pairs)
import Data.Aeson.Types (Parser, Series)
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Engine.Run.Codec (weightData, weightOf)
import Engine.Run.Stored.Decision (DecidedBy (..), Decision (..))
import Processes.Hooks.Data.Stored.Denial (
    Denial (..),
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    RuleName (..),
    ToolCallId (..),
    ToolName (..),
    Verdict (..),
 )
import Processes.Hooks.Data.Stored.Observation (
    Attempts (..),
    WatchdogWait (..),
    parseAttempts,
    watchdogWait,
 )
import Shared.Stored.Codec (ijsonNatural, verbatimAt)
import Shared.Stored.HttpStatus (HttpStatus (statusCode), parseHttpStatus)
import Shared.Stored.Id (AgentId (..), Key (..))
import Shared.Stored.StepArtifact (tag, tagged, unknownCase)
import Shared.Stored.Text (verbatimText)
import Shared.Stored.Words (parseTimeText, timeText)

decisionData :: Decision -> Series
decisionData decision =
    pair "by" (deciderEncoding decision.by)
        <> weightData decision.weight
        <> "words" .= verbatimText decision.words

decisionOf :: Object -> Parser Decision
decisionOf obj =
    Decision
        <$> (obj .: "by" >>= deciderOf)
        <*> weightOf obj
        <*> verbatimAt "words" obj

{- | The reason's key is @denial_reason@: the view @v_signals@ prints any
@reason@, and a denial's may quote the command.
-}
denialData :: Denial -> Series
denialData denial =
    agentData denial.caller
        <> foldMap (\(ToolCallId made) -> "tool_call_id" .= made) denial.toolCall
        <> pair "denied" (deniedEncoding denial.denied)
        <> pair "denier" (denierEncoding denial.denier)
        <> "denial_reason" .= denial.reason

denialOf :: Object -> Parser Denial
denialOf obj =
    Denial
        <$> agentOf obj
        <*> (fmap ToolCallId <$> obj .:? "tool_call_id")
        <*> (obj .: "denied" >>= deniedOf)
        <*> (obj .: "denier" >>= denierOf)
        <*> obj .: "denial_reason"

-- | The main agent is the one with no @agent@ key, as a hook names no id for it.
agentData :: Key -> Series
agentData = \case
    Main -> mempty
    AgentKey agent -> "agent" .= agent.agentIdText

agentOf :: Object -> Parser Key
agentOf obj = maybe Main (AgentKey . AgentId) <$> obj .:? "agent"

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

deciderEncoding :: DecidedBy -> Encoding
deciderEncoding =
    pairs . \case
        Lead -> tag "lead"
        Worker role -> tag "worker" <> "role" .= roleText role

deciderOf :: Value -> Parser DecidedBy
deciderOf = tagged "decider" $ \obj -> \case
    "lead" -> pure Lead
    "worker" -> Worker . AgentRole <$> obj .: "role"
    other -> unknownCase "decider" other

deniedEncoding :: DeniedCall -> Encoding
deniedEncoding =
    pairs . \case
        ShellCall command -> tag "shell" <> "command" .= command
        OtherCall (ToolName name) -> tag "other" <> "tool_name" .= name

deniedOf :: Value -> Parser DeniedCall
deniedOf = tagged "denied call" $ \obj -> \case
    "shell" -> ShellCall <$> obj .: "command"
    "other" -> OtherCall . ToolName <$> obj .: "tool_name"
    other -> unknownCase "denied call" other

denierEncoding :: Denier -> Encoding
denierEncoding =
    pairs . \case
        Guard (GuardName hook) -> tag "guard" <> "hook" .= hook
        Reviewer verdict -> tag "reviewer" <> verdictData verdict

denierOf :: Value -> Parser Denier
denierOf = tagged "denier" $ \obj -> \case
    "guard" -> Guard . GuardName <$> obj .: "hook"
    "reviewer" -> Reviewer <$> verdictOf obj
    other -> unknownCase "denier" other

verdictData :: Verdict -> Series
verdictData = \case
    Denied rule ->
        "verdict" .= ("denied" :: Text)
            <> foldMap (\(RuleName name) -> "rule" .= name) rule
    NoVerdict -> "verdict" .= ("no_verdict" :: Text)
    Unavailable -> "verdict" .= ("unavailable" :: Text)

verdictOf :: Object -> Parser Verdict
verdictOf obj =
    obj .: "verdict" >>= \case
        "denied" -> Denied . fmap RuleName <$> obj .:? "rule"
        "no_verdict" -> pure NoVerdict
        "unavailable" -> pure Unavailable
        other -> unknownCase "verdict" other
