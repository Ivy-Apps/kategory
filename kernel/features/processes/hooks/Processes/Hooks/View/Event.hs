-- | The JSON of a hook event, and of the model file the hooks keep beside a binding.
module Processes.Hooks.View.Event (
    parseHookEvent,
    fieldsOf,
    renderModel,
    modelIn,
) where

import Control.Monad (join)
import Data.Aeson (
    Object,
    Value (..),
    decodeStrict,
    eitherDecode,
    pairs,
    withObject,
    (.:),
    (.:?),
 )
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither, parseMaybe)
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as LBS
import Data.Either (partitionEithers)
import Data.List (find, genericLength)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Codec (modelData, modelOf, responseModelOf)
import Engine.Run.Stored.Span (
    Model,
    Provider (..),
    Response (..),
    namedModel,
    noTokens,
    parseHarness,
 )
import Facts.Notes.Api (Message (..), MessageId (..))
import Facts.Usage.Api (Reported (..))
import Facts.Usage.Api qualified as Usage
import Processes.Handover.Api (Tokens (..))
import Processes.Hooks.Data.Derived.Call (
    Agent (..),
    Call (..),
    Caller (..),
    Earlier (..),
    Opened (..),
    Origin (..),
    Tool,
    originName,
    toolName,
 )
import Processes.Hooks.Data.Derived.Event (
    Fields (..),
    HookEvent (..),
    Requests (..),
    ToolOutput (..),
    textAt,
 )
import Processes.Hooks.Data.Stored.Codec (watchdogWaitOf)
import Processes.Hooks.Data.Stored.Denial (
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    RuleName (..),
    ToolCallId (..),
    ToolName (..),
    Verdict (..),
 )
import Processes.Hooks.Data.Stored.Observation (
    SessionEndReason (..),
    errorKindText,
    sessionEndReasonText,
 )
import Shared.Stored.Artifact (AbsPath, absPath)
import Shared.Stored.Codec (ijsonNatural)
import Shared.Stored.Id (AgentId (..), parseSessionId)
import Shared.Stored.StepArtifact (parseNonBlank)
import Shared.Stored.Text (parseVerbatim)
import Shared.Stored.Trigger (startSourceName)

-- | The event on stdin; an unknown event, tool or source is an error, as in @agent_hook.py@.
parseHookEvent :: LBS.ByteString -> Either Text HookEvent
parseHookEvent input =
    first Text.pack $
        parseEither (withObject "hook event" eventFrom) =<< eitherDecode input

{- | An event's fields, its caller's first. The first key a parser here
cannot read is the error told, so the order of the keys is behaviour.
-}
eventFrom :: Object -> Parser HookEvent
eventFrom o = do
    call <- callFrom o
    (o .: "event" :: Parser Text) >>= \case
        "sessionStart" -> SessionStart call <$> openedFrom o
        "beforeTool" -> beforeToolFrom call o
        "afterTool" -> afterToolFrom call o
        "agentStart" -> pure (AgentStart call)
        "promptExpansion" -> PromptExpansion call <$> o .: "skill" <*> o .: "args"
        "agentStop" -> agentStopFrom call o
        "agentError" ->
            AgentError call <$> namedAt "error_type" errorKindText o <*> o .: "detail"
        "sessionEnded" ->
            SessionEnd call
                <$> (namedAt "reason" sessionEndReasonText o >>= byHarness)
                <*> (o .: "context_peak_tokens" >>= traverse ijsonNatural)
                <*> pure (messagesOf o)
        "toolDenied" ->
            ToolDenied call
                <$> toolCallFrom o
                <*> (o .: "denied" >>= withObject "denied" deniedCallFrom)
                <*> (o .: "denier" >>= withObject "denier" denierFrom)
                <*> o .: "reason"
        other ->
            fail $
                "no event "
                    <> Text.unpack other
                    <> ": sessionStart, beforeTool, afterTool, agentStart, promptExpansion, agentStop, agentError, sessionEnded or toolDenied"

callFrom :: Object -> Parser Call
callFrom o =
    Call . parseSessionId
        <$> o .: "session"
        <*> o .: "cwd"
        <*> callerFrom o
        <*> (o .: "harness" >>= harnessFrom)
        <*> pathAt "transcript_path" o
        <*> pathAt "launch_dir" o
  where
    harnessFrom = maybe (fail "no harness: empty") pure . parseHarness

-- | Both keys are required, as @agent_hook.py@ sends them; null is none.
callerFrom :: Object -> Parser Caller
callerFrom o = do
    agent <- o .: "agent"
    leadRole <- o .: "lead_role"
    case (agent, leadRole) of
        (Null, _) -> pure (Root (AgentRole <$> leadRole))
        (_, Nothing) -> SpawnedAgent <$> withObject "agent" agentFrom agent
        (_, Just _) -> fail "lead_role names the lead's role: a subagent's event names none"

-- | The prompt is optional: left out, as a harness that reads none sends it, is none.
agentFrom :: Object -> Parser Agent
agentFrom a =
    Agent . fmap AgentId
        <$> a .: "id"
        <*> (fmap AgentRole <$> a .: "role")
        <*> a .:? "prompt"

openedFrom :: Object -> Parser Opened
openedFrom o =
    Opened
        <$> namedAt "source" startSourceName o
        -- The key is required, as @agent_hook.py@ sends it; null is none.
        <*> ((o .: "request_model" :: Parser (Maybe Text)) *> modelOf o)

beforeToolFrom :: Call -> Object -> Parser HookEvent
beforeToolFrom call o = do
    _ <- o .: "history" :: Parser [Text]
    toolInput <- inputFrom o
    BeforeTool call
        <$> toolFrom o
        <*> toolCallFrom o
        <*> pure toolInput
        <*> spawnModel o toolInput
        <*> responseFrom o
        -- Left out or null is the agent's own, as @agent_hook.py@ reads it.
        <*> (o .:? "origin" >>= maybe (pure ByAgentCall) (named "origin" originName))
        <*> (earlierFrom <$> o .:? "denied")
        <*> pure (messagesOf o)

afterToolFrom :: Call -> Object -> Parser HookEvent
afterToolFrom call o =
    AfterTool call
        <$> toolFrom o
        <*> toolCallFrom o
        <*> inputFrom o
        <*> (ToolOutput . fieldsOf <$> (o .: "output" :: Parser Value))
        <*> (o .: "context" >>= traverse (withObject "context" contextSize))
  where
    contextSize c = Tokens <$> c .: "tokens"

agentStopFrom :: Call -> Object -> Parser HookEvent
agentStopFrom call o =
    AgentStop call . map AgentId
        <$> o .: "running"
        <*> responseFrom o
        <*> o .: "final_message"
        <*> (o .: "waits" >>= traverse (withObject "watchdog wait" watchdogWaitOf))
        <*> requestsOf o
        <*> pure (messagesOf o)

-- | A tool's input: an object, or the event is refused.
inputFrom :: Object -> Parser Fields
inputFrom o = fieldsOf . Object <$> (o .: "input" :: Parser Object)

-- | A payload's text values: a tool's output that is no object, as a client may give any value, has none.
fieldsOf :: Value -> Fields
fieldsOf = \case
    Object o -> Fields (Map.mapMaybe textIn (KeyMap.toMapText o))
    _ -> Fields Map.empty
  where
    textIn = \case
        String text -> Just text
        _ -> Nothing

toolFrom :: Object -> Parser Tool
toolFrom = namedAt "tool" toolName

toolCallFrom :: Object -> Parser (Maybe ToolCallId)
toolCallFrom o = fmap ToolCallId <$> o .: "call"

{- | No hook event carries a summed usage: v_usage sums the agent's requests,
so a span records none, and the key an older adapter still sends is ignored.
-}
responseFrom :: Object -> Parser Response
responseFrom o = Response noTokens <$> responseModelOf o

-- | No error here holds the command: it may hold a secret.
deniedCallFrom :: Object -> Parser DeniedCall
deniedCallFrom o =
    (o .: "type" :: Parser Text) >>= \case
        "shell" -> ShellCall <$> o .: "command"
        "other" -> OtherCall . ToolName <$> o .: "tool_name"
        other -> fail ("no denied call " <> Text.unpack other <> ": shell or other")

denierFrom :: Object -> Parser Denier
denierFrom o =
    (o .: "type" :: Parser Text) >>= \case
        "guard" -> Guard . GuardName <$> o .: "hook"
        "reviewer" -> Reviewer <$> verdictFrom o
        other -> fail ("no denier " <> Text.unpack other <> ": guard or reviewer")

-- | A denial's rule is a required key, as @agent_hook.py@ sends it; null is none.
verdictFrom :: Object -> Parser Verdict
verdictFrom o =
    (o .: "verdict" :: Parser Text) >>= \case
        "denied" -> Denied . fmap RuleName <$> o .: "rule"
        "no_verdict" -> pure NoVerdict
        "unavailable" -> pure Unavailable
        other ->
            fail
                ("no verdict " <> Text.unpack other <> ": denied, no_verdict or unavailable")

-- | A session's end as a harness tells it: chief's close is the kernel's own word.
byHarness :: SessionEndReason -> Parser SessionEndReason
byHarness reason = case reason of
    EndedByClear -> pure reason
    EndedByResume -> pure reason
    EndedByLogout -> pure reason
    EndedByExit -> pure reason
    EndedOtherwise -> pure reason
    EndedByChiefsClose -> fail "no harness ends a session by chief's close"

-- | The path at a key, null none. Not absolute is no path the contract allows: refused, as an unknown source is.
pathAt :: String -> Object -> Parser (Maybe AbsPath)
pathAt key o = o .: Key.fromString key >>= traverse absolute
  where
    absolute raw =
        maybe
            (fail ("no absolute normalised " <> key <> " " <> raw))
            pure
            (absPath raw)

-- | The value a required key names, by its own word ('named').
namedAt :: (Enum a, Bounded a) => String -> (a -> Text) -> Object -> Parser a
namedAt key name o = o .: Key.fromString key >>= named key name

-- | The value of this name; a word that names none is an error, telling what it should name.
named :: (Enum a, Bounded a) => String -> (a -> Text) -> Text -> Parser a
named what name raw =
    maybe
        (fail ("no " <> what <> " " <> Text.unpack raw))
        pure
        (find ((== raw) . name) [minBound ..])

{- | An agentStop's @requests@, a key left out or @null@ none. An item that
is no request is counted and left out, so one bad item never fails the stop.
-}
requestsOf :: Object -> Parser Requests
requestsOf o = do
    items <- fromMaybe [] <$> o .:? "requests"
    let (bad, good) = partitionEithers (map (parseEither (withObject "request" reportedOf)) items)
    pure (Requests good (genericLength bad))

{- | What the person said, a key left out none. An item that is no message is
left out, as is a value that is no list: saving their words never fails the event.
-}
messagesOf :: Object -> [Message]
messagesOf =
    fromMaybe []
        . parseMaybe (fmap (mapMaybe (parseMaybe message)) . (.: "messages"))
  where
    message = withObject "message" $ \m ->
        Message
            <$> (m .: "id" >>= maybe (fail "a blank id") (pure . MessageId) . parseNonBlank)
            <*> (m .: "text" >>= maybe (fail "a blank text") pure . parseVerbatim)
            <*> m .: "sent"

{- | One request's counts in its harness's own kinds ('Reported'): a hook's
are Claude Code's, a plugin's OpenCode's, which names no effort. A count left
out or @null@ is none, where the request may have none.
-}
reportedOf :: Object -> Parser Reported
reportedOf r = do
    effort <- r .:? "effort"
    reasoning <- r .:? "reasoning_output_tokens" >>= traverse ijsonNatural
    source <-
        (r .: "source" :: Parser Text) >>= \case
            "hook" -> pure (Usage.Hook effort reasoning)
            "plugin" -> case effort of
                Nothing -> pure (Usage.Plugin reasoning)
                Just _ -> fail "a plugin's request names no effort"
            other -> fail ("no request source " <> Text.unpack other <> ": hook or plugin")
    Reported
        <$> r .: "request_id"
        <*> r .: "time"
        <*> r .: "model"
        <*> pure source
        <*> count "input_tokens"
        <*> count "cache_read_input_tokens"
        <*> count "cache_write_input_tokens"
        <*> optionalCount "cache_write_5m_input_tokens"
        <*> optionalCount "cache_write_1h_input_tokens"
        <*> count "output_tokens"
  where
    count key = r .: key >>= ijsonNatural
    optionalCount key = r .:? key >>= traverse ijsonNatural

{- | A beforeTool's spawn model: its @input.model@, and its @provider_name@,
a key left out or @null@ none. A provider with no model is refused
('namedModel'), as @agent_hook.py@'s @parse_spawn_provider@ does.
-}
spawnModel :: Object -> Fields -> Parser (Maybe Model)
spawnModel o input = do
    provider <- o .:? "provider_name"
    case namedModel (textAt "model" input) (Provider <$> provider) of
        Right model -> pure model
        Left (Provider alone) ->
            fail ("provider_name " <> Text.unpack alone <> " names no input.model")

-- | The wire's @denied@: left out or null, as an adapter older than the key sends it, is allowed so far.
earlierFrom :: Maybe Bool -> Earlier
earlierFrom = \case
    Just True -> EarlierDenied
    Just False -> EarlierAllowed
    Nothing -> EarlierAllowed

-- | A model file's text: the model by the hook payload's own keys ('modelData').
renderModel :: Model -> Text
renderModel model =
    decodeUtf8Lenient
        (LBS.toStrict (encodingToLazyByteString (pairs (modelData (Just model)))))

-- | The model a model file's text names; any other text names none.
modelIn :: Text -> Maybe Model
modelIn text = join (parseMaybe modelOf =<< decodeStrict (encodeUtf8 text))
