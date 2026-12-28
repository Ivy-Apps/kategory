-- | The JSON of what the hooks saw; the hooks and the log spell a watchdog wait alike.
module Processes.Hooks.Data.Stored.Codec (
    observationData,
    observationReaders,
    watchdogWaitOf,
) where

import Data.Aeson (Object, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, Series)
import Data.Text (Text)
import Engine.Graph.Flow (AgentRole (..))
import Facts.Review.Api (findingIdAt, findingIdData, repairData, repairOf)
import Processes.Handbacks.Data.Stored.Codec (
    handbackRefusalData,
    handbackRefusalOf,
 )
import Processes.Handover.Data.Stored.Codec (tokensAt)
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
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
import Shared.Stored.Codec (ijsonNatural, spanIdOf)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.HttpStatus (HttpStatus (statusCode), parseHttpStatus)
import Shared.Stored.Id (AgentId (..), Key (..), SpanId (..))
import Shared.Stored.StepArtifact (named, unknownCase)
import Shared.Stored.Words (parseTimeText, timeText)

{- | An observation's payload: the main agent is the one with no @agent@
key, as a hook names no id for it.
-}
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
    InputRepaired repair ->
        "flag" .= repair.flag.flagNameText
            <> "given" .= repair.given
            <> "read_as" .= repair.readAs
  where
    agentData = \case
        Main -> mempty
        AgentKey agent -> "agent" .= agent.agentIdText

observationReaders :: [(Text, Object -> Parser Observation)]
observationReaders =
    [
        ( "agent_error"
        , \obj ->
            AgentErrored . maybe Main (AgentKey . AgentId)
                <$> obj .:? "agent"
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
            HandbackRefused . maybe Main (AgentKey . AgentId)
                <$> obj .:? "agent"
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
