{- | How the log writes the engine's events and reads them back, and how the
log, the CLI and the hand-back protocol spell the engine's saved words: a
stop, a hand-back's token, what a run waits on, a hand-over's reason, and a
span's model and token counts, which the hooks and the log read alike.
-}
module Engine.Run.Codec (
    engineEventData,
    engineEventReaders,
    spawnedData,
    spawnedOf,
    goneData,
    goneOf,
    saidData,
    saidOf,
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
    responseModelOf,
    modelData,
    modelOf,
    toldData,
    toldOf,
    weightData,
    weightOf,
) where

import Data.Aeson (Key, Object, Value, (.:), (.:?), (.=))
import Data.Aeson.Encoding (Encoding, pair, pairs)
import Data.Aeson.Types (Parser, Series)
import Data.Functor ((<&>))
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Graph.Stored.Waiting (Waiting (..))
import Engine.Run.Stored.Child (
    Child (..),
    Said (..),
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Concern (Concern (..), concernItems)
import Engine.Run.Stored.Event (
    AgentLaunch (..),
    EngineEvent (..),
    Note (..),
    RefusalCode (..),
    Session (..),
    Start (..),
 )
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Op (..),
    Parent (..),
    Principal (..),
 )
import Engine.Run.Stored.Span (
    AgentGone (..),
    Checkout (..),
    HandoverReason (..),
    Harness (..),
    Model (..),
    ModelId (..),
    Provider (..),
    Response (..),
    SpanEnding (..),
    SpanOrigin (..),
    SpanStart (..),
    TokenWord (..),
    Told (..),
    Usage (..),
    namedModel,
    parseHarness,
    parseModelId,
 )
import Engine.Run.Stored.Weight (Weight (..))
import Shared.Stored.Artifact (absPathText)
import Shared.Stored.Codec (
    bothOrNeither,
    childOf,
    ijsonNatural,
    named,
    nonBlankAt,
    oneLineAt,
    pathOf,
    planData,
    planOf,
    qidOf,
    repoData,
    repoOf,
    reviewsData,
    runFlowOf,
    runIdOf,
    sessionAt,
    shapeData,
    shapeOf,
    spanIdOf,
    tag,
    tagged,
    taskIdOf,
    taskRefData,
    taskRefOf,
    unknownCase,
 )
import Shared.Stored.Field qualified as Field
import Shared.Stored.FlowName (flowText)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (AgentId (..), SpanId (..), runIdText)
import Shared.Stored.QId (qidText)
import Shared.Stored.StepArtifact (
    Branch (..),
    nonBlankText,
    parseNonBlank,
    parseRepo,
    repoText,
    runFlowName,
    taskIdText,
 )
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (oneLineText)
import Shared.Stored.Trigger (Trigger (..), parseTrigger, triggerText)

engineEventData :: EngineEvent -> Series
engineEventData = \case
    Started start ->
        "flow" .= flowText (runFlowName start.flow)
            <> "notes_dir" .= start.notes
            <> "worktree" .= absPathText start.worktree
            <> repoData start.repo
            <> foldMap (("deadline" .=) . Field.encode Field.time) start.deadline
            <> reviewsData start.flow
            <> pair "principal" (principalEncoding start.principal)
            <> "interface" .= map opText (Set.toList start.interface)
    Extended why -> "reason" .= why
    Stopped stop -> stopData causeText stop
    Reopened why -> "reason" .= why
    Overridden (StateName to) why -> "to" .= to <> "reason" .= why
    Refused note ->
        "code" .= note.code.codeText <> "message" .= note.message <> "fix" .= note.fix
    Restarted -> mempty
    WorkerHandedBack (AgentRole role) line -> "role" .= role <> "line" .= oneLineText line
    AgentEnded agent -> "agent" .= agent.agentIdText
    Voided n why -> "seq" .= n <> "reason" .= why
    WorktreeMoved worktree repo -> "worktree" .= absPathText worktree <> repoData repo
    SessionStarted session ->
        "harness" .= (\(Harness name) -> name) session.harness
            <> foldMap (("transcript_path" .=) . absPathText) session.transcript
            <> foldMap (("launch_dir" .=) . absPathText) session.launchDir
            <> "source" .= triggerText session.trigger
            <> modelData session.model
            <> case session.trigger of
                ByInit agent -> foldMap (("agent" .=) . (.agentIdText)) agent
                ByHarness _ -> mempty
    -- The family only when it is not the role itself, as a line without it reads.
    SpanStarted start ->
        "agent_role" .= roleText start.role
            <> ( if start.family == start.role
                    then mempty
                    else "agent_family" .= roleText start.family
               )
            <> "harness" .= (\(Harness name) -> name) start.harness
            <> "brief" .= start.brief
            <> foldMap (("parent_span" .=) . (.spanSeq)) start.parent
            <> modelData start.model
            <> foldMap (\(StateName step) -> "step" .= step) start.step
            <> checkoutData start.checkout
            <> originData start.origin
    SpanEnded ended ending response head' ->
        "span" .= ended.spanSeq
            <> endingData ending
            <> responseData response
            <> foldMap (("head_revision" .=) . Field.encode Field.sha) head'
    SpanBound bound agent -> "span" .= bound.spanSeq <> "agent" .= agent.agentIdText
    Launched launch ->
        "repo" .= repoText launch.repo
            <> "worktree" .= absPathText launch.worktree
            <> "branch" .= Artifact.branchText launch.branch
            <> "title" .= Artifact.nonBlankText launch.title
            <> "session_id" .= Field.encode Field.session launch.session
    Titled title -> "title" .= oneLineText title

engineEventReaders :: [(Text, Object -> Parser EngineEvent)]
engineEventReaders =
    [ ("started", fmap Started . startOf)
    , ("extend", \obj -> Extended <$> obj .: "reason")
    , ("stop", fmap Stopped . stopOf causeText)
    , ("reopened", \obj -> Reopened <$> obj .: "reason")
    ,
        ( "overridden"
        , \obj ->
            Overridden . StateName
                <$> obj .: "to"
                <*> obj .: "reason"
        )
    , {- The required @code@ changes v1 in place, against the rule that a new
      required key bumps the version: no store with the older shape shipped
      (kernel-v2.db is the epic's only), so no reader meets a row without it.
      -}

        ( "refused"
        , \obj ->
            Refused
                <$> (Note . RefusalCode <$> obj .: "code" <*> obj .: "message" <*> obj .: "fix")
        )
    , ("restarted", \_ -> pure Restarted)
    ,
        ( "worker_handed_back"
        , \obj ->
            WorkerHandedBack . AgentRole
                <$> obj .: "role"
                <*> oneLineAt "line" obj
        )
    , ("agent_ended", \obj -> AgentEnded . AgentId <$> obj .: "agent")
    ,
        ( "voided"
        , \obj ->
            Voided
                <$> (obj .: "seq" >>= ijsonNatural)
                <*> obj .: "reason"
        )
    ,
        ( "worktree_moved"
        , \obj ->
            WorktreeMoved
                <$> (obj .: "worktree" >>= pathOf)
                <*> repoOf obj
        )
    ,
        ( "session_started"
        , \obj ->
            SessionStarted
                <$> ( Session
                        <$> (obj .: "harness" >>= named "harness" parseHarness)
                        <*> (obj .:? "transcript_path" >>= traverse pathOf)
                        <*> (obj .:? "launch_dir" >>= traverse pathOf)
                        <*> ( obj .:? "agent"
                                >>= \agent -> obj .: "source" >>= named "source" (parseTrigger (AgentId <$> agent))
                            )
                        <*> modelOf obj
                    )
        )
    , -- A line without a family, as every line before families, is its role's own.

        ( "span_started"
        , \obj -> do
            role <- AgentRole <$> obj .: "agent_role"
            family <- maybe role AgentRole <$> obj .:? "agent_family"
            SpanStarted
                <$> ( SpanStart role family
                        <$> (obj .: "harness" >>= named "harness" parseHarness)
                        <*> obj .: "brief"
                        <*> (obj .:? "parent_span" >>= traverse spanIdOf)
                        <*> modelOf obj
                        <*> (fmap StateName <$> obj .:? "step")
                        <*> checkoutOf obj
                        <*> (maybe Fresh Continues <$> (obj .:? "continues" >>= traverse spanIdOf))
                    )
        )
    ,
        ( "span_ended"
        , \obj ->
            SpanEnded
                <$> (obj .: "span" >>= spanIdOf)
                <*> endingOf obj
                <*> responseOf obj
                <*> ( obj .:? "head_revision"
                        >>= traverse (named "head revision" (Field.decode Field.sha))
                    )
        )
    ,
        ( "span_bound"
        , \obj ->
            SpanBound
                <$> (obj .: "span" >>= spanIdOf)
                <*> (AgentId <$> obj .: "agent")
        )
    ,
        ( "launched"
        , \obj ->
            Launched
                <$> ( AgentLaunch
                        <$> (obj .: "repo" >>= named "repo" parseRepo)
                        <*> (obj .: "worktree" >>= pathOf)
                        <*> (Branch <$> obj .: "branch")
                        <*> nonBlankAt "title" obj
                        <*> sessionAt obj
                    )
        )
    , ("titled", fmap Titled . oneLineAt "title")
    ]

{- | How a span ended, as OpenTelemetry's status and the kernel's token: only
@ok@ with a token ('toldData') and the hand-back, or @error@ with its type
and neither.
Any other pair is refused, so a wrong row reads as 'Run.Codec.Unknown'. A closing
message is an optional @final_message@ beside the @error@: a reader that
knows no such key still reads no hand-back (Must-Ignore, RFC 7493).
-}
endingData :: SpanEnding -> Series
endingData = \case
    WithHandback told handback ->
        "status_code" .= ("ok" :: Text)
            <> toldData told
            <> "handback" .= handback
    NoHandback message ->
        "status_code" .= ("error" :: Text)
            <> "error_type" .= ("no_handback" :: Text)
            <> foldMap ("final_message" .=) message

endingOf :: Object -> Parser SpanEnding
endingOf obj =
    obj .: "status_code" >>= \case
        "ok" ->
            absent "error_type"
                *> absent "final_message"
                *> (WithHandback <$> toldOf obj <*> obj .: "handback")
        "error" ->
            absent "handback_token"
                *> absent "handback_error"
                *> absent "handback"
                *> ( obj .: "error_type" >>= \case
                        "no_handback" -> NoHandback <$> obj .:? "final_message"
                        other -> unknownCase "error type" other
                   )
        other -> unknownCase "status code" other
  where
    absent :: Key -> Parser ()
    absent key =
        (obj .:? key :: Parser (Maybe Value)) >>= \case
            Nothing -> pure ()
            Just _ -> fail (show key <> " has no place beside this status_code")

-- | A stop, and a child's hand-back that ended so: its reason, as spelled, and its detail.
stopData :: (reason -> Text) -> Stop reason -> Series
stopData spell stop = "reason" .= spell stop.reason <> "detail" .= stop.why

stopOf ::
    (Bounded reason, Enum reason) =>
    (reason -> Text) -> Object -> Parser (Stop reason)
stopOf spell obj =
    Stop
        <$> (obj .: "reason" >>= named "stop reason" (parseByName spell))
        <*> obj .: "detail"

{- | Where a span's subagent works: @worktree@ and @base_revision@ both, or
neither for one in no repository.
-}
checkoutData :: Checkout -> Series
checkoutData = \case
    NoRepo -> mempty
    InRepo worktree base ->
        "worktree" .= absPathText worktree
            <> "base_revision" .= Field.encode Field.sha base

{- | How a span began: a spawn writes no key, a continuation @continues@,
the span it continues, as an OpenTelemetry span Link points at a causally
related span. A new optional key, so no version bump (ADR 0023). That is
safe only because the hook logs every continuation's 'SpanBound' right after
it: an older kernel, which would read the key away and take the
continuation for a new worker, reads @span_bound@ as unknown and refuses
to append to or resume the log.
-}
originData :: SpanOrigin -> Series
originData = \case
    Fresh -> mempty
    Continues continued -> "continues" .= continued.spanSeq

checkoutOf :: Object -> Parser Checkout
checkoutOf obj =
    (,) <$> obj .:? "worktree" <*> obj .:? "base_revision"
        >>= bothOrNeither "worktree" "base_revision"
        >>= \case
            Just (worktree, base) ->
                InRepo
                    <$> pathOf worktree
                    <*> named "base revision" (Field.decode Field.sha) base
            Nothing -> pure NoRepo

-- | The event is the union: @kind: tasked@ names the child's task, @untasked@ none.
spawnedData :: Child -> Series
spawnedData child = case child.task of
    Tasked ref -> tag "tasked" <> common <> taskRefData ref
    Untasked -> tag "untasked" <> common
  where
    common = "child" .= runIdText child.run <> "worktree" .= child.worktree

spawnedOf :: Object -> Parser Child
spawnedOf obj =
    Child
        <$> childOf obj
        <*> ( obj .: "kind" >>= \case
                "tasked" -> Tasked <$> taskRefOf obj
                "untasked" -> pure Untasked
                other -> unknownCase "spawned kind" other
            )
        <*> obj .: "worktree"

-- | The event is the union, by what ended the child's agent: each kind its own key.
goneData :: AgentGone -> Series
goneData = \case
    HandoverBy reason -> tag "handed_over" <> "handover" .= handoverReasonText reason
    Released why -> tag "released" <> "why" .= oneLineText why

goneOf :: Object -> Parser AgentGone
goneOf obj =
    obj .: "kind" >>= \case
        "handed_over" ->
            HandoverBy
                <$> (obj .: "handover" >>= named "handover reason" (parseByName handoverReasonText))
        "released" -> Released <$> oneLineAt "why" obj
        other -> unknownCase "gone kind" other

-- | The event is the union, by how the child's hand-back ended its work.
saidData :: Said -> Series
saidData = \case
    Finished summary weight -> tag "finished" <> "summary" .= oneLineText summary <> weightData weight
    AsksUp qid -> tag "asks_up" <> "qid" .= qidText qid
    Awaits on summary -> tag "awaits" <> "on" .= waitingText on <> "summary" .= oneLineText summary
    Ended stop -> tag "ended" <> stopData reasonText stop

saidOf :: Object -> Parser Said
saidOf obj =
    obj .: "kind" >>= \case
        "finished" -> Finished <$> oneLineAt "summary" obj <*> weightOf obj
        "asks_up" -> AsksUp <$> qidOf obj
        "awaits" ->
            Awaits
                <$> (obj .: "on" >>= named "awaited" (parseByName waitingText))
                <*> oneLineAt "summary" obj
        "ended" -> Ended <$> stopOf reasonText obj
        other -> unknownCase "hand-back kind" other

startOf :: Object -> Parser Start
startOf obj = do
    flow <- obj .: "flow" >>= named "flow" (parseByName flowText) >>= runFlowOf obj
    Start flow
        <$> obj .: "notes_dir"
        <*> (obj .: "principal" >>= principalOf)
        <*> ( Set.fromList
                <$> (obj .: "interface" >>= traverse (named "operation" (parseByName opText)))
            )
        <*> (obj .: "worktree" >>= pathOf)
        <*> repoOf obj
        <*> (obj .:? "deadline" >>= traverse (named "time" (Field.decode Field.time)))

-- | Who started the run, and for a parent run how it links the child and settles its plan.
principalEncoding :: Principal -> Encoding
principalEncoding =
    pairs . \case
        ByUser shape -> tag "user" <> shapeData shape
        ByRole parent shape plan ->
            tag "parent_run"
                <> "run" .= runIdText parent.run
                <> pair "link" (linkEncoding parent.link)
                <> shapeData shape
                <> planData plan
        ByCaller shape -> tag "caller" <> shapeData shape

principalOf :: Value -> Parser Principal
principalOf = tagged "principal" $ \obj -> \case
    "user" -> ByUser <$> shapeOf obj
    "parent_run" ->
        ByRole
            <$> (Parent <$> (obj .: "run" >>= runIdOf) <*> (obj .: "link" >>= linkOf))
            <*> shapeOf obj
            <*> planOf obj
    "caller" -> ByCaller <$> shapeOf obj
    other -> unknownCase "principal" other

-- | A fan-out's child names its task, or says it has none; a direct child is direct.
linkEncoding :: Link -> Encoding
linkEncoding =
    pairs . \case
        InFan (Tasked task) -> tag "task" <> "task" .= taskIdText task
        InFan Untasked -> tag "untasked"
        Direct -> tag "direct"

linkOf :: Value -> Parser Link
linkOf = tagged "link" $ \obj -> \case
    "task" -> InFan . Tasked <$> taskIdOf obj
    "untasked" -> pure (InFan Untasked)
    "direct" -> pure Direct
    other -> unknownCase "link" other

opText :: Op -> Text
opText = \case
    AskUser -> "ask_user"
    Await -> "await"
    Notify -> "notify"
    Hooks -> "hooks"
    Background -> "background"
    Spawner -> "spawner"
    Continuer -> "continuer"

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
'stopData', its @reason@ and @detail@. Chief closes only runs that no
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
