-- | The JSON of what the hooks saw, and of a decision; the hooks and the log spell a watchdog wait alike.
module Processes.Hooks.Data.Stored.Codec (
    observationData,
    observationReaders,
    watchdogWaitOf,
) where

import Data.Aeson (Object, Value, (.:), (.:?), (.=))
import Data.Aeson.Encoding (Encoding, pair, pairs)
import Data.Aeson.Types (Parser, Series)
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Engine.Run.Codec (weightData, weightOf)
import Engine.Run.Stored.Decision (DecidedBy (..), Decision (..))
import Facts.Review.Api (findingIdAt, findingIdData, repairData, repairOf)
import Processes.Handbacks.Data.Stored.Codec (
    handbackRefusalData,
    handbackRefusalOf,
 )
import Processes.Handover.Data.Stored.Codec (tokensAt)
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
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
    FlagName (..),
    InputRepair (..),
    Observation (..),
    Quiet (..),
    WakeDecision (..),
    WatchdogWait (..),
    decisionReasonText,
    decisionText,
    errorKindText,
    parseAttempts,
    sessionEndReasonText,
    sleepReasonText,
    wakeReasonText,
    watchdogWait,
 )
import Shared.Stored.Codec (
    ijsonNatural,
    named,
    spanIdOf,
    tag,
    tagged,
    unknownCase,
    verbatimAt,
 )
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.HttpStatus (HttpStatus (statusCode), parseHttpStatus)
import Shared.Stored.Id (AgentId (..), Key (..), SpanId (..))
import Shared.Stored.Text (verbatimText)
import Shared.Stored.Words (parseTimeText, timeText)

-- | An observation's payload.
observationData :: Observation -> Series
observationData = \case
    AgentErrored agent kind detail ->
        agentData agent <> "error_type" .= errorKindText kind <> "detail" .= detail
    SessionEnded reason peak ->
        "reason" .= sessionEndReasonText reason
            <> foldMap ("context_peak_tokens" .=) peak
    WatchdogWaited wait -> watchdogWaitData wait
    WakeArmed after -> "after_seconds" .= after.quietSeconds
    WakeChecked decision quiet ->
        "decision" .= decisionText decision
            <> "reason" .= decisionReasonText decision
            <> "quiet_seconds" .= quiet.quietSeconds
    HandoverContext tokens -> "input_tokens" .= tokens.tokenCount
    ResumeContext tokens -> "input_tokens" .= tokens.tokenCount
    ItemLoaded item tokens -> "seq" .= item <> "tokens" .= tokens.tokenCount
    HandbackRefused agent (AgentRole role) refusedSpan refusal handback ->
        agentData agent
            <> "role" .= role
            <> foldMap (("span" .=) . (.spanSeq)) refusedSpan
            <> handbackRefusalData refusal
            <> "handback" .= handback
    HandbackRepaired (AgentRole role) finding repair ->
        "role" .= role <> findingIdData finding <> repairData repair
    DecisionMade decision -> decisionData decision
    CallDenied denial -> denialData denial
    InputRepaired repair ->
        "flag" .= repair.flag.flagNameText
            <> "given" .= repair.given
            <> "read_as" .= repair.readAs

observationReaders :: [(Text, Object -> Parser Observation)]
observationReaders =
    [
        ( "agent_error"
        , \obj ->
            AgentErrored
                <$> agentOf obj
                <*> (obj .: "error_type" >>= named "error type" (parseByName errorKindText))
                <*> obj .: "detail"
        )
    ,
        ( "session_ended"
        , \obj ->
            SessionEnded
                <$> ( obj .: "reason"
                        >>= named "session end reason" (parseByName sessionEndReasonText)
                    )
                <*> (obj .:? "context_peak_tokens" >>= traverse ijsonNatural)
        )
    , ("watchdog_wait", fmap WatchdogWaited . watchdogWaitOf)
    ,
        ( "wake_armed"
        , \obj -> WakeArmed . Quiet <$> (obj .: "after_seconds" >>= ijsonNatural)
        )
    ,
        ( "wake_checked"
        , \obj ->
            WakeChecked
                <$> ( obj .: "decision" >>= \case
                        "woke" ->
                            Woke
                                <$> (obj .: "reason" >>= named "wake reason" (parseByName wakeReasonText))
                        "slept" ->
                            Slept
                                <$> (obj .: "reason" >>= named "sleep reason" (parseByName sleepReasonText))
                        other -> unknownCase "wake decision" other
                    )
                <*> (Quiet <$> (obj .: "quiet_seconds" >>= ijsonNatural))
        )
    , ("handover_context", fmap HandoverContext . inputTokensAt)
    , ("resume_context", fmap ResumeContext . inputTokensAt)
    ,
        ( "item_loaded"
        , \obj ->
            ItemLoaded
                <$> (obj .: "seq" >>= ijsonNatural)
                <*> tokensAt obj
        )
    ,
        ( "handback_refused"
        , \obj ->
            HandbackRefused
                <$> agentOf obj
                <*> (AgentRole <$> obj .: "role")
                <*> (obj .:? "span" >>= traverse spanIdOf)
                <*> handbackRefusalOf obj
                <*> obj .: "handback"
        )
    ,
        ( "handback_repaired"
        , \obj ->
            HandbackRepaired . AgentRole
                <$> obj .: "role"
                <*> findingIdAt obj
                <*> repairOf obj
        )
    , ("decision", fmap DecisionMade . decisionOf)
    , ("tool_denied", fmap CallDenied . denialOf)
    ,
        ( "input_repaired"
        , \obj ->
            fmap InputRepaired $
                InputRepair . FlagName
                    <$> obj .: "flag"
                    <*> obj .: "given"
                    <*> obj .: "read_as"
        )
    ]

inputTokensAt :: Object -> Parser Tokens
inputTokensAt obj = Tokens <$> (obj .: "input_tokens" >>= ijsonNatural)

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
