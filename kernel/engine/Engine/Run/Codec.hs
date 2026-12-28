{- | How the log, the CLI and the hand-back protocol spell the engine's saved
words: a stop, a hand-back's token, what a run waits on, a hand-over's reason,
and a span's model and token counts, which the hooks and the log read alike.
-}
module Engine.Run.Codec (
    stopText,
    causeText,
    reasonText,
    handoverReasonText,
    waitingText,
    stopToken,
    stopWire,
    parseStopLine,
    tokenWordName,
    tokenWordText,
    responseData,
    responseOf,
    responseModelOf,
    modelData,
    modelOf,
    toldData,
    toldOf,
    weightData,
    weightOf,
) where

import Data.Aeson (Object, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, Series)
import Data.Functor ((<&>))
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Effect (Waiting (..))
import Engine.Run.Stored.Child (Stop (..), StopCause (..), StopReason (..))
import Engine.Run.Stored.Concern (Concern (..), concernItems)
import Engine.Run.Stored.Span (
    HandoverReason (..),
    Model (..),
    ModelId (..),
    Provider (..),
    Response (..),
    TokenWord (..),
    Told (..),
    Usage (..),
    namedModel,
    parseModelId,
 )
import Engine.Run.Stored.Weight (Weight (..))
import Shared.Stored.Codec (ijsonNatural)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.StepArtifact (named, nonBlankText, parseNonBlank)

-- | A stop as a person reads it: its reason, then why.
stopText :: Stop StopCause -> Text
stopText stop = causeText stop.reason <> " " <> stop.why

-- | What ended a run, as the log and the store spell it: a reason given keeps its own spelling.
causeText :: StopCause -> Text
causeText = \case
    Gave reason -> reasonText reason
    ClosedByChief -> "closed"

-- | A reason an agent gives, as @state stop@ takes it.
reasonText :: StopReason -> Text
reasonText = \case
    Blocked -> "blocked"
    Failed -> "failed"
    Replan -> "replan"
    OutOfRounds -> "rounds"

-- | A hand-over's reason, as the log and the CLI spell it.
handoverReasonText :: HandoverReason -> Text
handoverReasonText = \case
    Context -> "context"
    User -> "user"
    Crash -> "crash"

-- | #360's @AWAIT <what> <refs>@: what a run hands up to be waited on.
waitingText :: Waiting -> Text
waitingText = \case
    Ci -> "ci"
    Merge -> "merge"

{- | A stop on the wire (#360): its hand-back token, and the prefix its why
takes there: the hand-back's spelling of a stop. The log's is
"Run.EventCodec"'s @reason@ and @detail@. Chief closes only runs that no
other run waits on, so nobody is handed its close: it reads there as blocked.
-}
stopToken :: StopCause -> (TokenWord, Text)
stopToken = \case
    Gave Blocked -> (BlockedWord, "")
    Gave Failed -> (FailedWord, "")
    Gave Replan -> (NeedsDecisionWord, "plan wrong: ")
    Gave OutOfRounds -> (BlockedWord, "out of rounds: ")
    ClosedByChief -> (BlockedWord, "closed by chief: ")

-- | A stop's hand-back token and its payload.
stopWire :: Stop StopCause -> (Text, Text)
stopWire stop = (tokenWordText word, prefix <> stop.why)
  where
    (word, prefix) = stopToken stop.reason

-- | The stop a hand-back's line 1 says, if it says one.
parseStopLine :: Text -> Maybe (Stop StopReason)
parseStopLine line = parseStop word (Text.drop 1 payload)
  where
    (word, payload) = Text.breakOn " " line

{- | The prefixed reasons are tried first, so @BLOCKED out of rounds: x@ reads as
'OutOfRounds', as the wire cannot tell it from a 'Blocked' whose why says so.
-}
parseStop :: Text -> Text -> Maybe (Stop StopReason)
parseStop token payload =
    listToMaybe
        [ Stop reason why
        | reason <- sortOn (Text.null . snd . stopToken . Gave) [minBound .. maxBound]
        , let (word, prefix) = stopToken (Gave reason)
        , tokenWordText word == token
        , Just why <- [Text.stripPrefix prefix payload]
        ]

-- | A hand-back token as the log and @state resume@ spell it: its wire word in lowercase.
tokenWordName :: TokenWord -> Text
tokenWordName = Text.toLower . tokenWordText

-- | A hand-back token as line 1 opens with it, on the wire (#360).
tokenWordText :: TokenWord -> Text
tokenWordText = \case
    ReadyWord -> "READY"
    NeedsDecisionWord -> "NEEDS_DECISION"
    AwaitWord -> "AWAIT"
    BlockedWord -> "BLOCKED"
    FailedWord -> "FAILED"

{- | What a span's requests got back, flat in the log's payload: its token
counts and @response_model@ (GenAI's @gen_ai.response.model@), each left
out when not reported.
-}
responseData :: Response -> Series
responseData response =
    usageData response.usage
        <> foldMap (\(ModelId name) -> "response_model" .= name) response.responseModel

-- | 'responseData' read back: a line from before models were recorded names none.
responseOf :: Object -> Parser Response
responseOf obj = Response <$> usageOf obj <*> responseModelOf obj

{- | A span's token counts, GenAI's @gen_ai.usage.*@: a count not reported is
left out, never 0. GenAI names no context peak, so @context_peak_tokens@ is
our own name, after its usage keys.
-}
usageData :: Usage -> Series
usageData usage =
    foldMap ("input_tokens" .=) usage.inputTokens
        <> foldMap ("output_tokens" .=) usage.outputTokens
        <> foldMap ("cache_read_input_tokens" .=) usage.cacheReadTokens
        <> foldMap ("cache_write_input_tokens" .=) usage.cacheWriteTokens
        <> foldMap ("context_peak_tokens" .=) usage.contextPeakTokens

{- | A span's token counts from the hook's @usage@ or the log's payload: a
count left out is not reported; one that is no I-JSON integer is refused.
-}
usageOf :: Object -> Parser Usage
usageOf obj =
    Usage
        <$> count "input_tokens"
        <*> count "output_tokens"
        <*> count "cache_read_input_tokens"
        <*> count "cache_write_input_tokens"
        <*> count "context_peak_tokens"
  where
    count key = obj .:? key >>= traverse ijsonNatural

{- | The model that answered, the hook's or the log's @response_model@:
left out or null is none, empty is refused. Optional on the hook too, so an
adapter older than the key still reads.
-}
responseModelOf :: Object -> Parser (Maybe ModelId)
responseModelOf obj =
    obj .:? "response_model"
        >>= traverse (maybe (fail "response_model: empty") pure . parseModelId)

{- | A model by OpenTelemetry's GenAI keys, each left out when unknown:
@request_model@ (@gen_ai.request.model@) and @provider_name@
(@gen_ai.provider.name@), as in
<https://github.com/open-telemetry/semantic-conventions-genai/blob/main/docs/gen-ai/client-invoke-agent.md>.
-}
modelData :: Maybe Model -> Series
modelData = foldMap $ \model ->
    "request_model" .= model.name
        <> foldMap (\(Provider provider) -> "provider_name" .= provider) model.provider

{- | A model from the hook's session start or the log's payload: a key left
out or @null@ is unknown, so a line before providers reads as none. A
provider with no model is refused ('namedModel'), as @agent_hook.py@'s
@parse_model@ does.
-}
modelOf :: Object -> Parser (Maybe Model)
modelOf obj = do
    name <- obj .:? "request_model"
    provider <- obj .:? "provider_name"
    case namedModel name (Provider <$> provider) of
        Right model -> pure model
        Left (Provider alone) ->
            fail ("provider_name " <> show (alone :: Text) <> " names no request_model")

{- | A hand-back as its end event tells it: the token, beside it what the
kernel did not read as @handback_concern@, or in an older log the finding
bullets it dropped as @handback_dropped@, either not empty, and for a
rejected one @failed@ with the reason as @handback_error@. An event logged
before the kernel rejected or dropped any has none of these and reads as
told. At most one of the three keys: @handback_error@ is refused beside any
token but @failed@, so a ready hand-back never carries an error.
-}
toldData :: Told -> Series
toldData = \case
    Told word -> "handback_token" .= tokenWordName word
    Concerned word concern ->
        "handback_token" .= tokenWordName word
            <> "handback_concern" .= concernItems concern
    Trimmed word dropped ->
        "handback_token" .= tokenWordName word <> "handback_dropped" .= dropped
    Rejected reason ->
        "handback_token" .= tokenWordName FailedWord
            <> "handback_error" .= nonBlankText reason

toldOf :: Object -> Parser Told
toldOf obj = do
    word <-
        obj .: "handback_token" >>= named "handback token" (parseByName tokenWordName)
    concern <- obj .:? "handback_concern"
    dropped <- obj .:? "handback_dropped"
    error' <- obj .:? "handback_error"
    case (concern, dropped, error') of
        (Nothing, Nothing, Nothing) -> pure (Told word)
        (Just items, Nothing, Nothing) -> pure (Concerned word (Concern items))
        (Nothing, Just bullets, Nothing) -> pure (Trimmed word bullets)
        (Nothing, Nothing, Just reason) -> rejected word reason
        _ ->
            fail
                "at most one of \"handback_concern\", \"handback_dropped\" and \"handback_error\""
  where
    rejected word reason = case word of
        FailedWord -> Rejected <$> named "handback error" parseNonBlank reason
        ReadyWord -> besideToken word
        NeedsDecisionWord -> besideToken word
        AwaitWord -> besideToken word
        BlockedWord -> besideToken word
    besideToken word =
        fail
            ( "\"handback_error\" has no place beside the handback token "
                <> show (tokenWordName word)
            )

{- | Only an 'Important' weight writes its key: a payload without one, as
every one before weights came, is 'Routine'.
-}
weightData :: Weight -> Series
weightData = \case
    Routine -> mempty
    Important -> "important" .= True

weightOf :: Object -> Parser Weight
weightOf obj =
    obj .:? "important" <&> \case
        Just True -> Important
        Just False -> Routine
        Nothing -> Routine
