{- | The hooks that keep a run's record as the agents work, without the model
remembering to (#360's hooks contract): the neutral hook event in
(frontend/hooks/agent_hook.py), what the run is asked, and the reply out.

@
resume    sessionStart          records session_started, and restarted for a fresh or resumed session; context: show and next
spawn     beforeTool delegate   records span_started, and a slice's worker sent when its brief names the slice; to the lead, context: next, and a warning off the advice
                                denies, in a spawner's run, a spawn its ready list does not admit, and in any run a verifier off its brief, recording spawn_refused
handback  beforeTool handback   records span_ended and a worker's hand-back, an implementer's for the slice its span's brief names; context: what it recorded
bind      afterTool shell       binds the agent to the run its @state init@ started or resumed; records session_started when another session bound it last
          afterTool delegate    links a subagent to its span, binds a worker to its spawner's run; records a hand-back or stop it made first
route     beforeTool shell      denies a @state@ command aimed at another run than the agent's
                                denies one of a session whose run another session took over since
          beforeTool edit,      denies an unbound lead's write: an edit, a commit, a push, a PR
          write, delegate       opened or merged, a spawn
begin     agentStart            context: how a spawned lead begins, or a worker's brief
          promptExpansion       context: how a typed lead skill begins; marks the agent a lead
          beforeTool skill      context: how a called lead skill begins; marks the agent a lead
stop      agentStop             records span_ended with no hand-back, and a child run's agent ended so, its children absent from those running too;
                                its watchdog waits as watchdog_wait in the runs the session is bound to;
                                stores the requests it reports beside every run
          afterTool stopAgent   records the stopped agent's span and child run ended so, and its slice's worker stopped
          agentError            records agent_error in the runs the session is bound to, and a subagent's span and child run ended as at its stop
          sessionEnded          records session_ended in the runs the session is bound to
sent      afterTool continueAgent  records chief_acted for a message chief sent to a session that no command logged; tells nothing
context   afterTool             records drain_started and hard_stop_crossed as a lead's context crosses its limits
denied    toolDenied            records tool_denied for a call a guard or the harness's reviewer blocked; tells nothing
@

Each finds the caller's run through its binding ("Processes.Hooks.Logic.Binding"),
and its reply names the run it acted on; @begin@ reads no run, and @stop@
says nothing at an agent's stop, as any context there keeps the agent going.
@denied@ alone falls back to the run the session's lead is bound to, takes a
run that is over too, and skips a denial the kernel's own hook logged
("Processes.Hooks.Logic.Denied").

@route@ denies a @state@ call at another run than the one the agent is
bound to, a lead's write before its run exists, and a lead's spawn its run
holds ("Processes.Handover.Logic.Relay"). @spawn@ denies, in a run whose spawner starts
its spawns, a lead's spawn the ready list does not admit
("App.Ready"'s @admit@), and in any run a verifier whose prompt is not its
brief: it decides and logs that in one write, so
two starts of one slot never both pass. None rewrites a call:
what a hook says is context, a refusal or an error too (fail open and tell);
auto mode denies a call a hook rewrote. Only the lead steers: a subagent's
spawn or question is ignored, but a hand-back, which only a subagent makes. A child run's hand-back is its own
@state@'s to record in its parent's run, so the hook leaves it be.
-}
module Processes.Hooks.Logic.Hook (
    HookName (..),
    hookName,
    hookPurpose,
    HookEvent (..),
    Call (..),
    Caller (..),
    callOf,
    Origin (..),
    Earlier (..),
    Spawn (..),
    Agent (..),
    Tool (..),
    StartSource (..),
    Opened (..),
    sessionOf,
    initSession,
    awaitsTakeOver,
    parseHookEvent,
    Job (..),
    Want (..),
    Called (..),
    Bind (..),
    Begin (..),
    End (..),
    Send (..),
    Requests (..),
    LeadSkill (..),
    Typed (..),
    typedOf,
    leadSkill,
    leadSkillName,
    flowSkill,
    resumePrompt,
    Gate (..),
    wants,
    isLead,
    keyOf,
    spawnedBegin,
    Delivery (..),
    delivery,
    wantRun,
    aboutRun,
    aboutKnown,
    silent,
    offAdvice,
    followedAt,
    spawnedBeside,
    runsNoStep,
    tracked,
    atWork,
    spawnedAt,
    opensChild,
    hookSources,
    spanStartedSource,
    spanContinuedSource,
    spanEndedSource,
    spanReplacedSource,
    sliceSentSource,
    selfResumeSource,
    observedSource,
    chiefSentSource,
    handbackRefusedSource,
    lineSource,
    unheldLines,
    HandbackVerdict (..),
    handbackVerdict,
    sliceStoppedSource,
    ParentChild (..),
    observedInputSources,
    archivedInput,
    agentEndedSource,
    agentReturnedSource,
    spanBoundSource,
    goneSource,
    handedUpSources,
    answeredDownSource,
    parkedDownSource,
    childSpawnedSource,
    childReopenedSource,
    spanOfCall,
    spanStartOf,
    trackedRole,
    restartOf,
    drainOf,
    loggedAlready,
    Reply (..),
    replyOf,
    toldOf,
    encodeReply,
) where

import App.Next (Readiness (..), pickInto)
import Control.Applicative ((<|>))
import Control.Monad (guard, mfilter)
import Data.Aeson (
    Object,
    Value (..),
    eitherDecode,
    encode,
    object,
    withObject,
    (.:),
    (.:?),
    (.=),
 )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as LBS
import Data.Either (partitionEithers)
import Data.Foldable qualified as Foldable
import Data.List (find, genericLength)
import Data.List.NonEmpty (NonEmpty, nonEmpty, toList)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Engine.Graph.Flow (AgentRole (..), ScopePath, roleText)
import Engine.Graph.Graph (
    Edge (..),
    Metered (..),
    Node (..),
    OpenGraph (..),
    Place (..),
    outOf,
    places,
 )
import Engine.Graph.Step (
    Sing,
    SomeOutcome (..),
    SomeStep (..),
    StateName,
    stepName,
 )
import Engine.Plan.Work (Kind (..))
import Engine.Run.Codec (modelOf, responseModelOf)
import Engine.Run.Stored.Decision (Decision (Decision))
import Engine.Run.Stored.Decision qualified as Decision
import Engine.Run.Stored.Event (EngineEvent (Restarted), Session (..))
import Engine.Run.Stored.Span (
    Checkout,
    Harness,
    Model (..),
    Provider (..),
    Response (..),
    SpanOrigin (..),
    SpanStart (..),
    namedModel,
    noTokens,
    parseHarness,
 )
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Gaps.Api (
    Gap (..),
    GapEvent (Gapped),
    GapLine (WellFormed),
    gapLineText,
 )
import Facts.Planning.Api qualified as Gather
import Facts.Planning.Api qualified as Ticket
import Facts.Review.Api qualified as Roles
import Facts.Usage.Api (Reported (..))
import Facts.Usage.Api qualified as Usage
import Facts.Workgraph.Api (Outcome (DraftDone))
import Facts.Workgraph.Api qualified as Build
import Facts.Workgraph.Api qualified as Fan
import Facts.Workgraph.Logic.Slice qualified as Slice
import GHC.Records (HasField (..))
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event (Recipient (..))
import Processes.Handbacks.Data.Stored.Refusal (
    Refusal (NoToken),
    RefusalCase (..),
 )
import Processes.Handbacks.Logic.Handback (
    LoggedLine (..),
    lineEvent,
    refusalText,
 )
import Processes.Handover.Data.Stored.SelfResume (
    SelfResume,
    Tokens (..),
    selfResumeType,
 )
import Processes.Handover.Logic.Relay (AtWork (..), Drain (..), childLeadTasks)
import Processes.Hooks.Data.Stored.Codec (watchdogWaitOf)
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
    ErrorKind,
    Observation (DecisionMade, HandbackRefused),
    SessionEndReason (..),
    WatchdogWait,
    errorKindText,
    observationLine,
    observationType,
    sessionEndReasonText,
 )
import Processes.Hooks.Logic.Binding (Slot, SpanLink (..), bindingIn)
import Run.Catalog (AnyOutcome (..), AnyStep (..), Layer (..))
import Run.Claim (Claim (..), latestClaim)
import Run.Event (
    Envelope (..),
    Event (HandedOver, Observed, OfEngine, OfGap, Took),
    Source (..),
    eventType,
    tookEvent,
    tookIn,
 )
import Run.Fold (Open (..), forks, leadsChildRuns, ledger, unvoided)
import Run.Role (drawnOutcomes, leads)
import Run.State (RunState (..), Worker (..), over)
import Run.Table (Steps, agentRoles, checker, familyOf, stepsRunBy)
import Shared.Stored.Artifact (AbsPath, absPath)
import Shared.Stored.Codec (ijsonNatural)
import Shared.Stored.FlowName (LedFlow (..))
import Shared.Stored.Id (
    AgentId (..),
    Key (..),
    RunId,
    SessionId,
    SpanId (..),
    digestOf,
    parseSessionId,
    runIdText,
    sessionText,
 )
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.StepArtifact (Branch, DraftPr (..))
import Shared.Stored.Text (
    OneLine,
    Verbatim,
    oneLineText,
    parseVerbatim,
    verbatimText,
 )
import Shared.Stored.Trigger (StartSource (..), Trigger (..), startSourceName)
import Shared.Stored.Words (tshow)
import System.FilePath (normalise, (</>))

data HookName
    = ResumeHook
    | SpawnHook
    | HandbackHook
    | BindHook
    | RouteHook
    | BeginHook
    | StopHook
    | SentHook
    | ContextHook
    | DeniedHook
    deriving stock (Eq, Show, Enum, Bounded)

-- | As @kernel/hooks.nix@ names them on the command line.
hookName :: HookName -> Text
hookName = \case
    ResumeHook -> "resume"
    SpawnHook -> "spawn"
    HandbackHook -> "handback"
    BindHook -> "bind"
    RouteHook -> "route"
    BeginHook -> "begin"
    StopHook -> "stop"
    SentHook -> "sent"
    ContextHook -> "context"
    DeniedHook -> "denied"

-- | What the hook does, as @state-hook --help@ lists it.
hookPurpose :: HookName -> Text
hookPurpose = \case
    ResumeHook -> "At session start: prints the run and its next action"
    SpawnHook -> "Before a delegate: next, and a warning off the advice"
    HandbackHook -> "Before a hand-back: records it, printing the record"
    BindHook -> "After a shell or delegate: binds the agent to its run"
    RouteHook -> "Denies a state call off its run, a write before init"
    BeginHook -> "At a spawn or a lead skill: how its work begins"
    StopHook -> "At a stop, error or session end: records what ended"
    SentHook -> "After a send to a session: records it in chief's run"
    ContextHook ->
        "After a tool: shows a lead its context under a state call, records it past its limits"
    DeniedHook -> "At a blocked call: records what was blocked, by whom"

{- | One event of the neutral contract. @history@ and @context@ are required,
never read. A tool's call carries the harness's id of it, when it gives one; a
hand-back and a stop what the agent's own requests got back.
-}
data HookEvent
    = SessionStart Call Opened
    | {- | The tool's call, its input, a spawn's model and its provider
      ('spawnModel'), what a hand-back's requests got back (none reported
      for any other tool), who made the call, and whether a hook before
      this one denied it.
      -}
      BeforeTool
        Call
        Tool
        (Maybe ToolCallId)
        Object
        (Maybe Model)
        Response
        Origin
        Earlier
    | {- | The tool's call, its input, its output as the client gave it, and
      the context the agent's newest model call sent, when the client knows it.
      -}
      AfterTool Call Tool (Maybe ToolCallId) Object Value (Maybe Tokens)
    | -- | A subagent starts, before its first turn.
      AgentStart Call
    | {- | A typed @/name@ expanded to its skill or command, by that name, and
      the words typed after it, verbatim: none when the harness gives none, or
      they are not the person's own.
      -}
      PromptExpansion Call Text (Maybe Text)
    | {- | The caller stops, and the agents still running in its session: its
      own id is among them when it is a subagent, so it is never read for it.
      What its own requests got back, and its closing message, when
      it left one: no hand-back, but what the lead may pipe in. Last, the
      harness's watchdog waits in its last turn, oldest first. Then the
      model requests the harness reports it made, each by its counts.
      -}
      AgentStop Call [AgentId] Response (Maybe Text) [WatchdogWait] Requests
    | {- | The caller's request failed for good, of this kind, with the
      harness's error text: it stops with no hand-back, and no 'AgentStop'
      follows.
      -}
      AgentError Call ErrorKind Text
    | {- | The caller's session ended, and why, with the most context one of
      its main agent's requests sent, when the harness reports it.
      -}
      SessionEnded Call SessionEndReason (Maybe Natural)
    | {- | The caller's tool call was blocked: the call as the agent asked for
      it, one of its blockers, and that blocker's own text. A call several
      block is one event for each.
      -}
      ToolDenied Call (Maybe ToolCallId) DeniedCall Denier Text
    deriving stock (Eq, Show)

{- | A hook's caller; a hook naming an empty session names none. The harness
running the session, the session's transcript and the directory it was
launched in, each when the harness names one.
-}
data Call = Call
    { session :: Maybe SessionId
    , cwd :: FilePath
    , caller :: Caller
    , harness :: Harness
    , transcript :: Maybe AbsPath
    , launchDir :: Maybe AbsPath
    }
    deriving stock (Eq, Show)

{- | Who makes a hook's call: the lead's root session, by the role it was
started as (@claude --agent review-lead@, the wire's @lead_role@) if any, or
a spawned subagent. One field, so no subagent names a lead's role.
-}
data Caller = Root (Maybe AgentRole) | SpawnedAgent Agent
    deriving stock (Eq, Show)

-- | The subagent making the call; the lead is none.
instance HasField "agent" Call (Maybe Agent) where
    getField call = case call.caller of
        Root _ -> Nothing
        SpawnedAgent agent -> Just agent

callOf :: HookEvent -> Call
callOf = \case
    SessionStart call _ -> call
    BeforeTool call _ _ _ _ _ _ _ -> call
    AfterTool call _ _ _ _ _ -> call
    AgentStart call -> call
    PromptExpansion call _ _ -> call
    AgentStop call _ _ _ _ _ -> call
    AgentError call _ _ -> call
    SessionEnded call _ _ -> call
    ToolDenied call _ _ _ _ -> call

{- | Who made a tool's call, as the wire's @origin@ names it: the agent
itself (@agent@, the wire's default), or the harness's spawner tool
(@spawner@), which starts a run's spawns for its lead. Only the harness sets
it, in no field of the call's input, so no agent can claim the spawner's.
-}
data Origin = ByAgentCall | BySpawnerTool
    deriving stock (Eq, Show, Enum, Bounded)

-- | As the wire spells it.
originName :: Origin -> Text
originName = \case
    ByAgentCall -> "agent"
    BySpawnerTool -> "spawner"

{- | The verdict of the hooks before this one in @agent_hook.py@'s chain,
as the wire's @denied@ tells it: a call one of them denied never runs, and
no event after it tells so.
-}
data Earlier = EarlierAllowed | EarlierDenied
    deriving stock (Eq, Show)

-- | The wire's @denied@: left out or null, as an adapter older than the key sends it, is allowed so far.
earlierFrom :: Maybe Bool -> Earlier
earlierFrom = \case
    Just True -> EarlierDenied
    Just False -> EarlierAllowed
    Nothing -> EarlierAllowed

{- | The subagent making the call; the lead is none. Each field is absent
when its harness gives none. Its prompt is the brief it was spawned with,
word for word: what binds it to its span when it starts (OpenCode gives none).
-}
data Agent = Agent {agentId :: Maybe AgentId, role :: Maybe AgentRole, prompt :: Maybe Text}
    deriving stock (Eq, Show)

-- | @vocabulary.json@'s tools, in its order.
data Tool
    = Shell
    | Read
    | Edit
    | Write
    | Delegate
    | HandbackTool
    | Web
    | Skill
    | StopAgent
    | ContinueAgent
    | Other
    deriving stock (Eq, Show, Enum, Bounded)

-- | What a session start tells beside its caller: why it started, and the model it asked for.
data Opened = Opened {source :: StartSource, model :: Maybe Model}
    deriving stock (Eq, Show)

-- | The session as its run keeps it ('SessionStarted').
sessionOf :: Call -> Opened -> Session
sessionOf call opened =
    Session
        { harness = call.harness
        , transcript = call.transcript
        , launchDir = call.launchDir
        , trigger = ByHarness opened.source
        , model = opened.model
        }

{- | The session a bind by @state init@ starts on its run: the caller's, by
its own facts and the model its session started with, unless the caller
names no session or the run's latest bind is the caller's already
('latestClaim'). A bind after another session's takes the run over from it,
so it is logged again. A subagent's bind names it: it leads a child run.

Known gap: the dedup is on the session only, so a fresh subagent that runs
@state init --resume@ on a child run its session already bound logs nothing,
and its tokens stay with its span's run. Keying it on the agent too would log
@restarted@ for each such bind and move the take-over seq.
-}
initSession ::
    (Foldable t) => Call -> Maybe Model -> t Envelope -> Maybe Session
initSession call model logged = do
    session <- call.session
    guard (((.session) <$> latestClaim logged) /= Just session)
    pure
        Session
            { harness = call.harness
            , transcript = call.transcript
            , launchDir = call.launchDir
            , trigger = ByInit (call.agent >>= (.agentId))
            , model
            }

{- | Whether the caller must take the run over before it drives it: the
session that bound the run last handed it over since, so the run waits for
a successor's own @state init --resume@, which logs the restart that tells
the advice its agents are gone. Its predecessor and a caller of no known
session are never held: a missed hook or env never blocks.
-}
awaitsTakeOver :: (Foldable t) => Maybe SessionId -> t Envelope -> Bool
awaitsTakeOver caller logged = case (caller, latestClaim logged) of
    (Just session, Just claim) ->
        session /= claim.session
            && or
                [ envelope.seq > claim.seq
                | envelope <- Foldable.toList logged
                , HandedOver _ <- [envelope.event]
                ]
    (Just _, Nothing) -> False
    (Nothing, _) -> False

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
            SessionEnded call
                <$> (namedAt "reason" sessionEndReasonText o >>= byHarness)
                <*> (o .: "context_peak_tokens" >>= traverse ijsonNatural)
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
    toolInput <- o .: "input"
    BeforeTool call
        <$> toolFrom o
        <*> toolCallFrom o
        <*> pure toolInput
        <*> spawnModel o toolInput
        <*> responseFrom o
        -- Left out or null is the agent's own, as @agent_hook.py@ reads it.
        <*> (o .:? "origin" >>= maybe (pure ByAgentCall) (named "origin" originName))
        <*> (earlierFrom <$> o .:? "denied")

afterToolFrom :: Call -> Object -> Parser HookEvent
afterToolFrom call o =
    AfterTool call
        <$> toolFrom o
        <*> toolCallFrom o
        <*> o .: "input"
        <*> o .: "output"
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
spawnModel :: Object -> Object -> Parser (Maybe Model)
spawnModel o input = do
    provider <- o .:? "provider_name"
    case namedModel (textAt "model" input) (Provider <$> provider) of
        Right model -> pure model
        Left (Provider alone) ->
            fail ("provider_name " <> Text.unpack alone <> " names no input.model")

toolName :: Tool -> Text
toolName = \case
    Shell -> "shell"
    Read -> "read"
    Edit -> "edit"
    Write -> "write"
    Delegate -> "delegate"
    HandbackTool -> "handback"
    Web -> "web"
    Skill -> "skill"
    StopAgent -> "stopAgent"
    ContinueAgent -> "continueAgent"
    Other -> "other"

{- | What a hook does: ask the caller's run, bind an agent to its run, route
a call to the agent's run, tell how work begins, end an agent, or record a
send or a blocked call.
-}
data Job
    = Asks Want
    | Binds Bind
    | Routes Gate
    | Begins Begin
    | Ends End
    | Sends Send
    | Records Denial
    deriving stock (Eq, Show)

{- | A call @route@ weighs: a shell command (its text), or a write no run may
miss. An edit or write carries its file, joined to the caller's directory
when relative; 'Nothing' when its input names none.
-}
data Gate
    = RunsShell Text
    | Edits (Maybe FilePath)
    | Writes (Maybe FilePath)
    | -- | A spawn, of the role its input names, if any, by its call, if named.
      Spawns (Maybe AgentRole) (Maybe ToolCallId)
    deriving stock (Eq, Show)

-- | What a hook asks of the worktree's run.
data Want
    = -- | Why the session started.
      ResumeRun Opened
    | {- | The role the lead spawns, when its input names one, the span it
      starts, when its call makes one, who made the call, and whether an
      earlier hook denied it.
      -}
      SpawnRole (Maybe AgentRole) (Maybe Spawn) Origin Earlier
    | -- | A subagent's spawn: only the span it starts.
      StartsSpan Spawn
    | {- | A step runner's hand-back ('trackedRole'): its message, who sent it,
      its role, and what its own requests got back.
      -}
      HandedBack Text Agent AgentRole Response
    | -- | Any other subagent's hand-back, its message and what its requests got back: only its span ends.
      SpanHandback Text Response
    | {- | A lead's context after a tool's call ran, and what it ran: the run
      records the limits it crossed, and the lead sees its context.
      -}
      ContextGrew (Maybe ToolCallId) Called Tokens
    deriving stock (Eq, Show)

{- | What a tool's call ran: a shell call's command, a read's file, else
only its tool.
-}
data Called = CalledShell Text | CalledRead AbsPath | CalledTool Tool
    deriving stock (Eq, Show)

{- | A subagent spawned, as its spawn call names it: the call, its role, its
brief in full, and the model it asks for, if any.
-}
data Spawn = Spawn
    { toolCall :: ToolCallId
    , role :: AgentRole
    , brief :: Text
    , model :: Maybe Model
    }
    deriving stock (Eq, Show)

data Bind
    = -- | The caller to the run its @state init@ printed.
      BindSelf RunId
    | {- | A subagent the caller spawned, by its agent id: linked to the span
      its spawn call started, and, a flow role's worker, by its role, bound to
      the caller's run.
      -}
      BindSpawned AgentId (Maybe ToolCallId) (Maybe AgentRole)
    deriving stock (Eq, Show)

-- | Whose work begins, and where its text goes.
data Begin
    = -- | A spawned lead (an engineer, a 10x), which leads a run of its own.
      SpawnedLead
    | -- | A spawned step runner.
      SpawnedWorker AgentRole
    | -- | A lead skill typed as @/name@, and what its words ask: context beside the prompt.
      TypedSkill LeadSkill (Maybe Typed)
    | -- | A lead skill the agent called: context beside the call.
      CalledSkill LeadSkill
    deriving stock (Eq, Show)

{- | What ends with an agent: its span, and the child run it leads, if it
handed nothing back ("App.Shell"'s @agentEnded@).
-}
data End
    = {- | The caller stopped, by its key (the lead's is 'Main'), and the agents
      still running: its children absent from them ended too. What its own
      requests got back, and its closing message, if any: a subagent's span
      ends on it; the lead has no span. The watchdog's waits in its last turn,
      and the requests it reported.
      -}
      Stops Key [AgentId] Response (Maybe Text) [WatchdogWait] Requests
    | -- | The caller stopped this agent.
      StopsAgent AgentId
    | {- | The caller, by its key, failed for good, of this kind, with this
      text: it stopped with no hand-back.
      -}
      Fails Key ErrorKind Text
    | -- | The caller's session ended, and why, with its main agent's context peak.
      EndsSession SessionEndReason (Maybe Natural)
    deriving stock (Eq, Show)

{- | A message the session's lead sent to another session, which took it: the
call, the address or name it went to, and its text.
-}
data Send = Send {toolCall :: ToolCallId, to :: Recipient, message :: Verbatim}
    deriving stock (Eq, Show)

{- | The model requests an agent's stop reported, and how many of its items
were no request: counted, so an adapter's bug never reads as no usage.
-}
data Requests = Requests {reported :: [Reported], unread :: Natural}
    deriving stock (Eq, Show)

{- | What the hook asks of the run, 'Nothing' when it has nothing to do: a
subagent's spawn or question, or a hand-back the run does not follow (a
reviewer's goes to its review-lead). A hook at an event it is not declared on
is an error.
-}
wants :: Steps -> HookName -> HookEvent -> Either Text (Maybe Job)
wants steps hook event = first told $ case hook of
    ResumeHook -> resumeWants steps event
    SpawnHook -> spawnWants steps event
    HandbackHook -> handbackWants steps event
    BindHook -> bindWants steps event
    RouteHook -> routeWants event
    BeginHook -> beginWants steps event
    StopHook -> stopWants event
    SentHook -> sentWants event
    ContextHook -> contextWants steps event
    DeniedHook -> deniedWants event
  where
    told Undeclared =
        "state-hook " <> hookName hook <> " does not run at " <> eventName event

-- | As the wire spells the event.
eventName :: HookEvent -> Text
eventName = \case
    SessionStart _ _ -> "sessionStart"
    BeforeTool {} -> "beforeTool"
    AfterTool {} -> "afterTool"
    AgentStart _ -> "agentStart"
    PromptExpansion {} -> "promptExpansion"
    AgentStop {} -> "agentStop"
    AgentError {} -> "agentError"
    SessionEnded {} -> "sessionEnded"
    ToolDenied {} -> "toolDenied"

-- | The hook ran at an event @kernel/hooks.nix@ does not declare it on: 'wants' tells which.
data Undeclared = Undeclared

resumeWants :: Steps -> HookEvent -> Either Undeclared (Maybe Job)
resumeWants steps = \case
    SessionStart call opened -> Right . askedByLead steps call.agent $ ResumeRun opened
    BeforeTool {} -> Left Undeclared
    AfterTool {} -> Left Undeclared
    AgentStart _ -> Left Undeclared
    PromptExpansion {} -> Left Undeclared
    AgentStop {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    SessionEnded {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

{- | Every spawn in a run starts a span; only the lead's is a step of its
flow. A spawn an earlier hook denied never runs: a subagent's starts
nothing, and the lead's only logs the run's own refusal, if any.
-}
spawnWants :: Steps -> HookEvent -> Either Undeclared (Maybe Job)
spawnWants steps = \case
    BeforeTool call _ toolCall input model _ origin earlier ->
        Right $
            askedByLead steps call.agent (SpawnRole role spawn origin earlier) <|> spanOnly
      where
        role = roleAt input
        spawn = Spawn <$> toolCall <*> role <*> textAt "prompt" input <*> pure model
        spanOnly = case earlier of
            EarlierAllowed -> Asks . StartsSpan <$> spawn
            EarlierDenied -> Nothing
    SessionStart {} -> Left Undeclared
    AfterTool {} -> Left Undeclared
    AgentStart _ -> Left Undeclared
    PromptExpansion {} -> Left Undeclared
    AgentStop {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    SessionEnded {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

-- | Every subagent's hand-back ends its span; a step runner's is also its run's ('trackedRole').
handbackWants :: Steps -> HookEvent -> Either Undeclared (Maybe Job)
handbackWants steps = \case
    BeforeTool call _ _ input _ response _ _ -> Right $ do
        agent <- call.agent
        message <- textAt "message" input
        pure . Asks $ case trackedRole steps agent of
            Just role -> HandedBack message agent role response
            Nothing -> SpanHandback message response
    SessionStart {} -> Left Undeclared
    AfterTool {} -> Left Undeclared
    AgentStart _ -> Left Undeclared
    PromptExpansion {} -> Left Undeclared
    AgentStop {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    SessionEnded {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

bindWants :: Steps -> HookEvent -> Either Undeclared (Maybe Job)
bindWants steps = \case
    AfterTool _ tool toolCall input output _ ->
        Right $ Binds <$> bindOf steps tool toolCall input output
    SessionStart {} -> Left Undeclared
    BeforeTool {} -> Left Undeclared
    AgentStart _ -> Left Undeclared
    PromptExpansion {} -> Left Undeclared
    AgentStop {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    SessionEnded {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

routeWants :: HookEvent -> Either Undeclared (Maybe Job)
routeWants = \case
    BeforeTool call tool toolCall input _ _ _ _ ->
        Right $ Routes <$> gateOf call tool toolCall input
    SessionStart {} -> Left Undeclared
    AfterTool {} -> Left Undeclared
    AgentStart _ -> Left Undeclared
    PromptExpansion {} -> Left Undeclared
    AgentStop {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    SessionEnded {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

beginWants :: Steps -> HookEvent -> Either Undeclared (Maybe Job)
beginWants steps = \case
    AgentStart call -> Right $ Begins <$> (spawnedBegin steps =<< (.role) =<< call.agent)
    PromptExpansion _ skill args ->
        Right $
            (\typed -> Begins . TypedSkill typed $ typedOf =<< args) <$> leadSkill skill
    BeforeTool _ tool _ input _ _ _ _ -> Right $ do
        guard (tool == Skill)
        Begins . CalledSkill <$> (leadSkill =<< textAt "skill" input)
    SessionStart {} -> Left Undeclared
    AfterTool {} -> Left Undeclared
    AgentStop {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    SessionEnded {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

stopWants :: HookEvent -> Either Undeclared (Maybe Job)
stopWants = \case
    AgentStop call running response message waits requests ->
        Right . Just . Ends $
            Stops (keyOf call.agent) running response message waits requests
    AgentError call kind detail ->
        Right . Just . Ends $ Fails (keyOf call.agent) kind detail
    SessionEnded _ reason peak -> Right . Just . Ends $ EndsSession reason peak
    -- The id of the agent a call stopped is in its input, as @agent_hook.py@ passes it.
    AfterTool _ tool _ input _ _ -> Right $ do
        guard (tool == StopAgent)
        Ends . StopsAgent . AgentId <$> textAt "task_id" input
    SessionStart {} -> Left Undeclared
    BeforeTool {} -> Left Undeclared
    AgentStart _ -> Left Undeclared
    PromptExpansion {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

-- | Only chief's own sends count, and a subagent is never chief.
sentWants :: HookEvent -> Either Undeclared (Maybe Job)
sentWants = \case
    AfterTool call tool toolCall input output _ -> Right $ do
        guard (isNothing call.agent && tool == ContinueAgent)
        Sends <$> sendOf toolCall input output
    SessionStart {} -> Left Undeclared
    BeforeTool {} -> Left Undeclared
    AgentStart _ -> Left Undeclared
    PromptExpansion {} -> Left Undeclared
    AgentStop {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    SessionEnded {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

contextWants :: Steps -> HookEvent -> Either Undeclared (Maybe Job)
contextWants steps = \case
    AfterTool call tool toolCall input _ size ->
        Right $
            askedByLead steps call.agent . ContextGrew toolCall (calledOf call tool input)
                =<< size
    SessionStart {} -> Left Undeclared
    BeforeTool {} -> Left Undeclared
    AgentStart _ -> Left Undeclared
    PromptExpansion {} -> Left Undeclared
    AgentStop {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    SessionEnded {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

deniedWants :: HookEvent -> Either Undeclared (Maybe Job)
deniedWants = \case
    ToolDenied call toolCall denied denier reason ->
        Right . Just . Records $ Denial (keyOf call.agent) toolCall denied denier reason
    SessionStart {} -> Left Undeclared
    BeforeTool {} -> Left Undeclared
    AfterTool {} -> Left Undeclared
    AgentStart _ -> Left Undeclared
    PromptExpansion {} -> Left Undeclared
    AgentStop {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    SessionEnded {} -> Left Undeclared

-- | What only a lead asks of the run: a subagent asks nothing ('isLead').
askedByLead :: Steps -> Maybe Agent -> Want -> Maybe Job
askedByLead steps agent want =
    if isLead steps agent then Just (Asks want) else Nothing

-- | The call @route@ weighs, if it is one.
gateOf :: Call -> Tool -> Maybe ToolCallId -> Object -> Maybe Gate
gateOf call tool toolCall input = case tool of
    Shell -> RunsShell <$> textAt "command" input
    Edit -> Just (Edits (fileOf call input))
    Write -> Just (Writes (fileOf call input))
    Delegate -> Just (Spawns (roleAt input) toolCall)
    Read -> Nothing
    HandbackTool -> Nothing
    Web -> Nothing
    Skill -> Nothing
    StopAgent -> Nothing
    ContinueAgent -> Nothing
    Other -> Nothing

{- | The message a session took: its @msg_id@ alone tells so, as a refused send
and a resumed subagent have none. A call with no id is none: a hook run twice
would log it twice.
-}
sendOf :: Maybe ToolCallId -> Object -> Value -> Maybe Send
sendOf toolCall input output = do
    _ <- textAt "msg_id" =<< objectOf output
    Send
        <$> toolCall
        <*> (Recipient <$> textAt "to" input)
        <*> (parseVerbatim =<< textAt "message" input)

{- | How a spawned agent begins: a role that leads a flow runs its own
run, a step runner or a member of its family its steps; any other agent is
no business of the flows.
-}
spawnedBegin :: Steps -> AgentRole -> Maybe Begin
spawnedBegin steps spawned = case leads spawned of
    Just _ -> Just SpawnedLead
    Nothing
        | tracked steps spawned -> Just (SpawnedWorker spawned)
        | otherwise -> Nothing

{- | What the words typed after a lead skill ask: to take a run over
(@/engineer resume <run>@, or @/10x-engineer resume@ for its newest run), or
a new run's goal, word for word. A take-over is never a goal: its run keeps
the one it started with.
-}
data Typed = Resume | Goal Verbatim
    deriving stock (Eq, Show)

{- | What these typed words ask; 'Nothing' for blank ones. Any words led by
@resume@ are a take-over: the skill reads its run id, not the kernel.
-}
typedOf :: Text -> Maybe Typed
typedOf args = case Text.words args of
    "resume" : _ -> Just Resume
    _ -> Goal <$> parseVerbatim args

{- | The skills a lead's run begins under, as the skill catalog names them
(@frontend/skills/custom@): the engineer's, the 10x's, the architect's
and the upgrader's.

Typed here, as no source names them apart: the step table's @skills@ (which
the kernel does not read) puts them on the leads' inline steps, and a flow's
name is not its skill's (the @10x@ flow runs under @10x-engineer@).
-}
data LeadSkill
    = EngineerSkill
    | TenXSkill
    | ArchitectSkill
    | UpgraderSkill
    | ChiefSkill
    deriving stock (Eq, Show, Enum, Bounded)

-- | The lead skill a name names; 'Nothing' for any other skill.
leadSkill :: Text -> Maybe LeadSkill
leadSkill name = find ((== name) . leadSkillName) [minBound ..]

leadSkillName :: LeadSkill -> Text
leadSkillName = \case
    EngineerSkill -> "engineer"
    TenXSkill -> "10x-engineer"
    ArchitectSkill -> "architect"
    UpgraderSkill -> "upgrader"
    ChiefSkill -> "chief"

-- | The lead skill a led flow's run begins under: a fresh session resumes the run with it.
flowSkill :: LedFlow -> LeadSkill
flowSkill = \case
    Engineer -> EngineerSkill
    TenX -> TenXSkill
    Architect -> ArchitectSkill
    Upgrader -> UpgraderSkill
    Fleet -> ChiefSkill

-- | The prompt a fresh session takes the run on with, @/engineer resume <run>@: 'typedOf' reads its words as 'Resume'.
resumePrompt :: LedFlow -> RunId -> Text
resumePrompt flow run = "/" <> leadSkillName (flowSkill flow) <> " resume " <> runIdText run

{- | What a tool's result binds: a shell command that ran @state init@ binds
its caller to the run init printed, a rerun (a resume) again; a spawn links
its subagent to its span, and binds a flow role's worker, which never inits.
A lead spawned (an engineer) binds itself by its own init, in its own
worktree; any other role is no worker of the run, never under its gates.
-}
bindOf :: Steps -> Tool -> Maybe ToolCallId -> Object -> Value -> Maybe Bind
bindOf steps tool toolCall input output = case tool of
    Shell
        | Just command <- textAt "command" input
        , "state init" `Text.isInfixOf` command ->
            BindSelf <$> (bindingIn =<< textAt "stdout" =<< objectOf output)
        | otherwise -> Nothing
    Delegate ->
        (\child -> BindSpawned (AgentId child) toolCall worker)
            <$> (textAt "agentId" =<< objectOf output)
      where
        worker = mfilter (inFlows steps) (roleAt input)
    Read -> Nothing
    Edit -> Nothing
    Write -> Nothing
    HandbackTool -> Nothing
    Web -> Nothing
    Skill -> Nothing
    StopAgent -> Nothing
    ContinueAgent -> Nothing
    Other -> Nothing

-- | Whose binding a call reads: a subagent's own, else the session's.
keyOf :: Maybe Agent -> Key
keyOf = \case
    Just Agent {agentId = Just agent} -> AgentKey agent
    -- The adapter gives a lead started as an agent (@--agent@) no agent at all.
    Just Agent {agentId = Nothing} -> Main
    Nothing -> Main

-- | Where a want goes: to the caller's run, or into its slot's stash to wait for its binding.
data Delivery = ToRun | Stash Slot
    deriving stock (Eq, Show)

{- | A subagent's hand-back seen before its spawner's hook bound it (a step
runner's) or linked its span (any other's) waits in its stash, which that hook
replays; every other want goes to the caller's run. A subagent with no slot
(no store) has nowhere to wait: its run is none.
-}
delivery ::
    Want -> Key -> Maybe Slot -> Maybe RunId -> Maybe SpanLink -> Delivery
delivery want key slot bound linked = case want of
    HandedBack {} -> waits bound
    SpanHandback {} -> waits linked
    ResumeRun _ -> ToRun
    SpawnRole {} -> ToRun
    StartsSpan _ -> ToRun
    ContextGrew {} -> ToRun
  where
    waits :: Maybe a -> Delivery
    waits found = case (key, found) of
        (AgentKey _, Nothing) -> maybe ToRun Stash slot
        (AgentKey _, Just _) -> ToRun
        (Main, _) -> ToRun

{- | The run a want from a slot answers to: a lead's hand-back to the run
its span is in, none before its spawner's hook linked it ('delivery' stashes
it), and every other want to the bound run. A lead's own init bound its slot
to the run it leads (@led@), which its hand-back is not part of: that run's
own hand-back may have removed its worktree already.
-}
wantRun :: Want -> Maybe RunId -> Maybe RunId -> Maybe SpanLink -> Maybe RunId
wantRun want led bound linked = case want of
    HandedBack {}
        | isJust led && led == bound -> (.run) <$> linked
        | otherwise -> bound
    SpanHandback {} -> bound
    ResumeRun _ -> bound
    SpawnRole {} -> bound
    StartsSpan _ -> bound
    ContextGrew {} -> bound

-- | A hook's text, naming the run it acted on; nothing said is nothing.
aboutRun :: RunId -> Text -> Text
aboutRun run said
    | Text.null said = said
    | otherwise = "run " <> runIdText run <> ": " <> said

-- | A hook's text, naming the run when one is known: none is before the hook found it.
aboutKnown :: Maybe RunId -> Text -> Text
aboutKnown = maybe id aboutRun

-- | The file a read, edit or write names, joined to the caller's directory: an absolute one stays as it is.
fileOf :: Call -> Object -> Maybe FilePath
fileOf call input = (call.cwd </>) . Text.unpack <$> textAt "file_path" input

{- | What a call of this tool with this input ran. A read's file is
normalised, so it equals an artifact's path ('AbsPath'); a @..@ or a
symlink stays as written.
-}
calledOf :: Call -> Tool -> Object -> Called
calledOf call tool input = case tool of
    Shell -> maybe (CalledTool Shell) CalledShell (textAt "command" input)
    Read ->
        maybe (CalledTool Read) CalledRead (absPath . normalise =<< fileOf call input)
    Edit -> CalledTool tool
    Write -> CalledTool tool
    Delegate -> CalledTool tool
    HandbackTool -> CalledTool tool
    Web -> CalledTool tool
    Skill -> CalledTool tool
    StopAgent -> CalledTool tool
    ContinueAgent -> CalledTool tool
    Other -> CalledTool tool

-- | The role a spawn's input names, if any.
roleAt :: Object -> Maybe AgentRole
roleAt input = AgentRole <$> textAt "subagent_type" input

textAt :: Text -> Object -> Maybe Text
textAt key input = case KeyMap.lookup (Key.fromText key) input of
    Just (String text) -> Just text
    _ -> Nothing

-- | A tool's output when it is an object: a client may give any value.
objectOf :: Value -> Maybe Object
objectOf = \case
    Object o -> Just o
    _ -> Nothing

{- | The lead is no subagent, or one whose role the flows do not know: the
engineer a 10x spawns runs its own flow. A review-lead spawning reviewers is a
worker.
-}
isLead :: Steps -> Maybe Agent -> Bool
isLead steps = \case
    Nothing -> True
    Just agent -> all (not . inFlows steps) agent.role

-- | Whether a flow spawns this role's family: a step's runner, or one spawned beside the advice.
inFlows :: Steps -> AgentRole -> Bool
inFlows steps role = familyOf steps role `elem` (agentRoles steps <> beside)

{- | A role whose hand-back this hook reads: one of a step's runner's
family. Its spawn is logged, so the lead hands back only once it returned; a
reviewer or checker spawned beside reports to its spawner alone.
-}
tracked :: Steps -> AgentRole -> Bool
tracked steps role = familyOf steps role `elem` agentRoles steps

{- | The agent's role, when its family runs a step, whose hand-back the run
reads ('tracked'): its own role, which the hand-back records.
-}
trackedRole :: Steps -> Agent -> Maybe AgentRole
trackedRole steps agent = mfilter (tracked steps) agent.role

{- | The run's workers of a tracked role, oldest first: those the lead hands
back and restarts after. A span of another role, an Explore agent's, holds
neither.
-}
atWork :: Steps -> RunState -> [Worker]
atWork steps state = filter (tracked steps . (.role)) state.workers

{- | Whether the run records this step runner's hand-back: one also spawned
beside the advice, or leading the run's child runs, only while the run is at
a step the role runs, or while the flow forks its step and the run's 'ledger'
has a child of its role open, wherever the run is; one of no step of this flow
('runsNoStep') never. A child run records its own in its parent's run, so its
lead's own hand-back past that child's await is no step's: it ends the lead's
span alone (a review-lead's, once the run is at pick).
-}
followedAt :: Steps -> OpenGraph -> RunState -> AgentRole -> Bool
followedAt steps g state role =
    not onlyAtItsStep || atStep runsIt state.at || (childOpen && forksIt)
  where
    onlyAtItsStep =
        spawnedBeside steps role
            || leadsChildRuns g family
            || runsNoStep steps g role
    childOpen = any ((== family) . (.family)) (ledger g state)
    forksIt = any (runsIt . (.step)) (forks g state)
    family = familyOf steps role
    runsIt = runsStep steps role

-- | Whether the role runs a step of this name.
runsStep :: Steps -> AgentRole -> StateName -> Bool
runsStep steps role name =
    or [stepName s == name | AnyStep _ (SomeStep s) <- stepsRunBy steps role]

{- | What a lead's spawn of this role records: at a fork of the step the
role runs, the spawn of a child the group then waits for. At a place one
pick leads from into that fork, the pick and then the spawn: each spawn
leads back there, so parallel spawns in one message each record theirs.
The spawn hook carries no child id, so a spawn seen twice records twice:
none is deduplicated.
-}
spawnedAt :: Steps -> OpenGraph -> Node -> AgentRole -> [Event]
spawnedAt steps g at spawned = case at of
    At place ->
        fromMaybe [] . listToMaybe $
            [ [event]
            | AnyStep l (SomeStep s) <- runs
            , stepName s == place.name
            , Just event <- [opening place.scope l s]
            ]
                <> [ [Took place.scope pick, event]
                   | AnyStep l (SomeStep s) <- runs
                   , (into, Edge {to = At forking}) <- outOf place g.edges
                   , forking.name == stepName s
                   , pickInto g at forking == Just into
                   , pick <- take 1 [o | o <- drawnOutcomes, tookEvent place.scope o == into]
                   , Just event <- [opening forking.scope l s]
                   ]
    Out -> []
    Exit -> []
  where
    runs = stepsRunBy steps spawned

-- | Whether a lead's spawn of this step's role records the step's spawn: 'spawnedAt's rule, scope aside.
opensChild :: Layer k -> Sing (s :: k) -> Bool
opensChild l s = isJust (opening mempty l s)

-- | The event of a step's spawn of a child: only an action that opens children has one.
opening :: ScopePath -> Layer k -> Sing (s :: k) -> Maybe Event
opening scope l s = case l of
    GatherLayer -> case s of
        Gather.Research -> Just (tookIn scope Gather.ResearchSpawned)
        Gather.Interview -> Nothing
        Gather.DeriskResearch -> Just (tookIn scope Gather.DeriskResearchSpawned)
        Gather.DeriskInterview -> Nothing
        Gather.Discuss -> Nothing
        Gather.Notes -> Nothing
        Gather.Detect -> Nothing
    PlanLayer -> Nothing
    BuildLayer -> Nothing
    ReviewLayer -> Nothing
    ReviewRunLayer -> Nothing
    ShipLayer -> Nothing
    TicketLayer -> case s of
        Ticket.ReviewCode -> Just (tookIn scope Ticket.ReviewCodeSpawned)
        Ticket.WriteTicket -> Nothing
        Ticket.Explain -> Nothing
        Ticket.Doc -> Nothing
        Ticket.Brief -> Nothing
    FanLayer -> Nothing
    PickLayer -> Nothing
    FuelLayer -> Nothing

{- | Spawned beside the advised role, never instead of it: a reviewer a
re-review's review-lead spawns for large fixes, a fact-gap researcher, a
checker for the full check.
-}
beside :: [AgentRole]
beside = [Roles.reviewer, Fan.researcher, checker]

-- | Whether this role's family is spawned beside the advised role ('beside').
spawnedBeside :: Steps -> AgentRole -> Bool
spawnedBeside steps role = familyOf steps role `elem` beside

{- | Whether this role's family runs no step of the flow, nor leads its child
runs (whose fan is their lead's step): the 10x lead's own ci-fixer or fixer
of a task's PR. Its hand-back ends its span alone, as a worker's beside the
advice does.
-}
runsNoStep :: Steps -> OpenGraph -> AgentRole -> Bool
runsNoStep steps g role =
    not (leadsChildRuns g (familyOf steps role))
        && not (any (runsStep steps role . (.name)) (places g))

{- | The hooks stay silent on a run that is over, bound by its draft PR to
another branch than HEAD's (@Nothing@: a detached HEAD), or whose drafted PR
GitHub reports merged or closed (@Nothing@: no PR read).
-}
silent ::
    Maybe Branch -> Maybe Readiness -> NonEmpty Envelope -> RunState -> Bool
silent headBranch readiness envelopes state =
    over state
        || any
            (\bound -> Just bound /= headBranch || prOver)
            (boundBranch envelopes)
  where
    prOver = case readiness of
        Just IsMerged -> True
        Just IsClosed -> True
        Just IsDraft -> False
        Just IsReady -> False
        Nothing -> False

-- | The branch of the run's latest draft PR not voided, as GitHub reported it.
boundBranch :: NonEmpty Envelope -> Maybe Branch
boundBranch envelopes =
    listToMaybe
        [ draft.branch
        | Envelope
            { event = Took _ (AnyOutcome BuildLayer (SomeOutcome _ _ (DraftDone draft)))
            } <-
            reverse . fst . unvoided $ toList envelopes
        ]

{- | The warning on a spawn off the advice: a flow role whose family is
neither the advised role's nor one spawned beside it. Slices run one after
another, so at a slices' await a slice's worker spawns while the advice
names another slice's merge, and at the refactor a slice's implementer
while it names the refactorer. A role outside the flows (Explore, Plan) is no step of the run.
-}
offAdvice :: Steps -> Node -> AgentRole -> AgentRole -> Maybe Text
offAdvice steps at advised spawned
    | not (inFlows steps spawned) = Nothing
    | family == familyOf steps advised || spawnedBeside steps spawned = Nothing
    | Set.member family Slice.kind.workers && atStep Fan.awaitsSlices at = Nothing
    | family == Fan.implementer && atStep (== stepName Build.Refactor) at = Nothing
    | otherwise =
        Just $
            "state: the advice is SPAWN "
                <> roleText advised
                <> ", not "
                <> roleText spawned
  where
    family = familyOf steps spawned

-- | Whether the node is a step whose name passes this test.
atStep :: (StateName -> Bool) -> Node -> Bool
atStep holds = \case
    At place -> holds place.name
    Out -> False
    Exit -> False

{- | What a session start records: a fresh or resumed session lost every
agent the lead had at work, its workers too, so the advice sends them again;
a compacted or cleared one lost none, as Claude Code keeps background agents
across both. A run with no agent at work records nothing.
-}
restartOf :: Steps -> StartSource -> RunState -> Maybe Event
restartOf steps source state = case source of
    Startup -> lost
    Resumed -> lost
    Compact -> Nothing
    Clear -> Nothing
  where
    lost = case drainOf steps state of
        Drained -> Nothing
        Busy _ -> Just (OfEngine Restarted)

-- | The agents the run's lead sent that are at work: a step's workers, then the child leads of its fan-outs.
drainOf :: Steps -> RunState -> Drain
drainOf steps state =
    maybe Drained Busy . nonEmpty $
        map WorkerAtWork (atWork steps state)
            <> map ChildLeadAtWork (childLeadTasks state)

{- | The ids of a hook's records, one per event it appends, in order: a hash
of the run, the agent and its message, so the same hand-back seen twice
appends once (#360 call 18).
-}
hookSources :: RunId -> Agent -> AgentRole -> Text -> [Source]
hookSources run agent (AgentRole role) message =
    [ hookId
        [ runIdText run
        , maybe "" (.agentIdText) agent.agentId
        , role
        , message
        , tshow n
        ]
    | n <- [0 :: Int ..]
    ]

{- | The id of a hand-back's refusal ('Processes.Hooks.Data.Stored.Observation.HandbackRefused'):
logged once per message, apart from 'hookSources', so a later replay of the
same message is never read as logged already ('loggedAlready').
-}
handbackRefusedSource :: RunId -> Maybe AgentId -> AgentRole -> Text -> Source
handbackRefusedSource run agent (AgentRole role) message =
    hookId
        [ runIdText run
        , maybe "" (.agentIdText) agent
        , role
        , message
        , "handback_refused"
        ]

{- | The id of the event a hand-back's line logs, apart from 'hookSources':
keyed on the line, not the message, so a retry in other words logs it once.
-}
lineSource :: RunId -> Maybe AgentId -> LoggedLine -> Source
lineSource run agent line =
    hookId ([runIdText run, maybe "" (.agentIdText) agent] <> lineKey line)

{- | The lines the log does not hold yet from another caller. A lead pipes a
hand-back in with no agent id, so there a role's line equals the same line
from any agent of that role. A line this caller logged itself needs no rule:
its 'lineSource' is logged, so the log skips it.
-}
unheldLines ::
    RunId -> Maybe AgentId -> NonEmpty Envelope -> [LoggedLine] -> [LoggedLine]
unheldLines run agent envelopes = filter (not . held)
  where
    held line = case agent of
        Just _ -> lineSource run Nothing line `elem` fmap (.source) envelopes
        Nothing -> lineKey line `elem` keys
    keys = map lineKey (mapMaybe (lineOf . (.event)) (toList envelopes))

{- | What names a line in its run: its role, its event's type and its words,
free text last. A gap's area is left out: the run may have moved on before a retry.
-}
lineKey :: LoggedLine -> [Text]
lineKey line = case line of
    LoggedGap gap ->
        [ roleText gap.reporter
        , logged
        , gapLineText (WellFormed gap.source gap.kind gap.severity gap.text)
        ]
    LoggedDecision role weight said ->
        [roleText role, logged, weightKey weight, verbatimText said]
  where
    logged = eventType (lineEvent line)
    weightKey = \case
        Routine -> "routine"
        Important -> "important"

-- | The line an event could have been logged from: a gap, or a worker's decision.
lineOf :: Event -> Maybe LoggedLine
lineOf event = gap <|> decision
  where
    gap = do
        OfGap (Gapped found) <- Just event
        Just (LoggedGap found)
    decision = do
        Observed (DecisionMade (Decision (Decision.Worker role) weight said)) <-
            Just event
        Just (LoggedDecision role weight said)

-- | What a worker's refused hand-back meets at its hook: let through, or denied with what the worker fixes.
data HandbackVerdict
    = LetThrough
    | DenyOnce Text
    deriving stock (Eq, Show)

{- | A worker's hand-back whose line 1 opens with no token is denied once,
so the worker itself calls again with a token: only while the log, read
before this refusal is written, holds no refusal of this agent's. Any other
refusal, or any retry, is let through, and the lead settles it as before.
-}
handbackVerdict :: Key -> [Event] -> RefusalCase -> HandbackVerdict
handbackVerdict key logged = \case
    NoTokenCase
        | refusedBefore -> LetThrough
        | otherwise ->
            DenyOnce
                ( "The hand-back is refused: "
                    <> refusalText NoToken
                    <> ".\nHand back again, line 1 opening with one of them.\n"
                )
    NoAreaCase -> LetThrough
    NoSimplifiedCase -> LetThrough
    NotAwaitableCase -> LetThrough
    WhyCase -> LetThrough
  where
    refusedBefore = key `elem` [by | Observed (HandbackRefused by _ _ _ _) <- logged]

{- | The id of a span's start: a hash of the run and the call that spawned
it, so a spawn hook fired twice logs once and calls spawned in one message
log one each.
-}
spanStartedSource :: RunId -> ToolCallId -> Source
spanStartedSource run (ToolCallId toolCall) =
    hookId [runIdText run, toolCall, "span_started"]

-- | The id of a span's end, however it ended: a span ends once, whichever hook fired first.
spanEndedSource :: RunId -> SpanId -> Source
spanEndedSource run ended =
    hookId [runIdText run, tshow ended.spanSeq, "span_ended"]

{- | The id of a real hand-back's end replacing the hand-back-less end a
span had ('Run.Fold.endSpan'): logged once, as the first end is.
-}
spanReplacedSource :: RunId -> SpanId -> Source
spanReplacedSource run ended =
    hookId [runIdText run, tshow ended.spanSeq, "span_replaced"]

{- | The id of a self-resume step a tool's call logged: logged once,
however often its hook fires. A call with no id logs it as the CLI does.
-}
selfResumeSource :: RunId -> Maybe ToolCallId -> SelfResume -> Source
selfResumeSource run toolCall step = case toolCall of
    Just (ToolCallId made) -> hookId [runIdText run, made, selfResumeType step]
    Nothing -> Cli

{- | The id of an observation a tool's call logged, by what it observed:
logged once, however often its hook fires. A call with no id logs it as the
CLI does.
-}
observedSource :: RunId -> Maybe ToolCallId -> Observation -> Source
observedSource run toolCall seen = case toolCall of
    Just (ToolCallId made) ->
        hookId [runIdText run, made, observationType seen, observationLine seen]
    Nothing -> Cli

-- | The id of a message chief's call sent: logged once, however often its hook fires.
chiefSentSource :: RunId -> ToolCallId -> Source
chiefSentSource run (ToolCallId toolCall) =
    hookId [runIdText run, toolCall, "chief_acted"]

-- | The id of a slice's worker sent by a spawn call: logged once, however often the spawn hook fires.
sliceSentSource :: RunId -> ToolCallId -> Source
sliceSentSource run (ToolCallId toolCall) =
    hookId [runIdText run, toolCall, "slice_spawned"]

-- | The id of a slice's worker stopped with its span: logged once, as the span's end is.
sliceStoppedSource :: RunId -> SpanId -> Source
sliceStoppedSource run stopped =
    hookId [runIdText run, tshow stopped.spanSeq, "slice_stopped"]

{- | The ids of what a hook's input told, one per observation, in order: a
hash of the whole input, so a hook fired twice logs nothing new.
-}
observedInputSources :: Text -> [Source]
observedInputSources input =
    [hookId [input, tshow n, "observed"] | n <- [0 :: Int ..]]

{- | The input an archived session's end is keyed on ('observedInputSources'),
as no hook tells it. The time makes a session resumed and ended again a second end.
-}
archivedInput :: SessionId -> UTCTime -> Text
archivedInput session at =
    Text.unwords ["chief archive", sessionText session, tshow at]

-- | The id of a child run's agent ended without a hand-back, in the child's log.
agentEndedSource :: RunId -> AgentId -> Source
agentEndedSource run agent =
    hookId [runIdText run, agent.agentIdText, "agent_ended"]

-- | The id of a child run's agent ended, in its parent's log.
agentReturnedSource :: RunId -> AgentId -> Source
agentReturnedSource parent agent =
    hookId [runIdText parent, agent.agentIdText, "agent_returned"]

-- | The id of an agent's 'Engine.Run.Stored.Event.SpanBound' to a span: logged once per span and agent.
spanBoundSource :: SpanLink -> AgentId -> Source
spanBoundSource link agent =
    hookId
        [runIdText link.run, tshow link.spanId.spanSeq, agent.agentIdText, "span_bound"]

-- | The id, in the parent's log, of a child's agent gone: one per handover, by its line in the child's log.
goneSource :: RunId -> Natural -> Source
goneSource child handoverSeq =
    hookId [runIdText child, tshow handoverSeq, "gone"]

{- | The ids, in the parent's log, of a child's hand-back, one per event it
appends, in order: a hash of the child and what makes the hand-back one.
-}
handedUpSources :: RunId -> Text -> [Source]
handedUpSources child once =
    [hookId [runIdText child, once, tshow n] | n <- [0 :: Int ..]]

-- | A run and one it spawned: named, as swapped they hash to another id.
data ParentChild = ParentChild {parent :: RunId, child :: RunId}

-- | The id of an answer written down in the asking child's log: a retry appends it once.
answeredDownSource :: ParentChild -> QId -> Source
answeredDownSource link qid =
    hookId [runIdText link.parent, qidText qid, runIdText link.child]

-- | 'answeredDownSource' of a park: its reason makes a later park, or the answer, new.
parkedDownSource :: ParentChild -> QId -> OneLine -> Source
parkedDownSource link qid why =
    hookId
        [ runIdText link.parent
        , qidText qid
        , runIdText link.child
        , "parked"
        , oneLineText why
        ]

-- | The id of a child's @spawned@ in its parent's log: a retried init appends it once.
childSpawnedSource :: ParentChild -> Source
childSpawnedSource link = hookId [runIdText link.parent, runIdText link.child]

-- | The id of a child's @reopened@, by the line of the stop it undoes, if any: one per stop.
childReopenedSource :: ParentChild -> Maybe Natural -> Source
childReopenedSource link stopSeq =
    hookId
        [ runIdText link.parent
        , runIdText link.child
        , maybe "" tshow stopSeq
        , "reopened"
        ]

-- | The span this call started in these lines, if it did ('spanStartedSource').
spanOfCall :: (Foldable t) => RunId -> ToolCallId -> t Envelope -> Maybe SpanId
spanOfCall run toolCall logged =
    SpanId . (.seq)
        <$> find ((== spanStartedSource run toolCall) . (.source)) logged

{- | A span's start: the spawn, with its role's family, by the harness the
session runs on, under the span of its spawner, if any, at the step the run
is at, in the checkout the shell read before the lock.
-}
spanStartOf ::
    Steps -> Harness -> Maybe SpanId -> StateName -> Checkout -> Spawn -> SpanStart
spanStartOf steps harness parent step checkout spawn =
    SpanStart
        { role = spawn.role
        , family = familyOf steps spawn.role
        , harness
        , brief = spawn.brief
        , parent
        , model = spawn.model
        , step = Just step
        , checkout
        , origin = Fresh
        }

{- | The id of a continuation's start: a hash of the run, the agent and the
span it continues, so a start hook fired twice logs one, and each later
continuation of the agent, of the span before it, logs its own.
-}
spanContinuedSource :: RunId -> AgentId -> SpanId -> Source
spanContinuedSource run agent continued =
    hookId
        [ runIdText run
        , agent.agentIdText
        , tshow continued.spanSeq
        , "span_continued"
        ]

{- | The id these parts hash to. The logs hold it: another part, order or
spelling logs an old record a second time.
-}
hookId :: [Text] -> Source
hookId = Hook . digestOf

{- | A hand-back the log holds already: its first record's id is logged. The
hook then records nothing, not even a refusal of the step it moved past.
-}
loggedAlready :: NonEmpty Envelope -> [Source] -> Bool
loggedAlready envelopes = \case
    source : _ -> any ((== source) . (.source)) envelopes
    [] -> False

-- | What a hook prints: nothing, or the result of its event.
data Reply
    = Quiet
    | -- | @beforeTool@'s context.
      Allow Text
    | -- | @beforeTool@'s refusal of the call, and why: @route@'s, and @spawn@'s in a spawner's run.
      Deny Text
    | -- | The context of every other event.
      Note Text
    deriving stock (Eq, Show)

-- | The reply carrying what the run said; an empty text is nothing to say.
replyOf :: Job -> Text -> Reply
replyOf job said
    | Text.null said = Quiet
    | otherwise = toldOf job said

-- | Context only: what a refusal or an error says, never a deny.
toldOf :: Job -> Text -> Reply
toldOf job said = case job of
    Asks (ResumeRun _) -> Note said
    Asks (SpawnRole {}) -> Allow said
    Asks (StartsSpan _) -> Allow said
    Asks (HandedBack {}) -> Allow said
    Asks (SpanHandback {}) -> Allow said
    Asks (ContextGrew {}) -> Note said
    Binds _ -> Note said
    Routes _ -> Allow said
    Begins SpawnedLead -> Note said
    Begins (SpawnedWorker _) -> Note said
    Begins (TypedSkill _ _) -> Note said
    Begins (CalledSkill _) -> Allow said
    -- Any context at an agent's stop keeps it going: a failure there is told nowhere.
    Ends (Stops {}) -> Quiet
    Ends (StopsAgent _) -> Note said
    -- The harness drops what a hook says at an error or a session's end.
    Ends (Fails {}) -> Quiet
    Ends (EndsSession {}) -> Quiet
    -- A record chief never asked for: it is best effort, and its failure is no news.
    Sends _ -> Quiet
    -- The harness drops what a hook says at a blocked call.
    Records _ -> Quiet

-- | @agent_hook.py@'s @emit_result@: nothing when there is nothing to say.
encodeReply :: Reply -> Maybe LBS.ByteString
encodeReply = \case
    Quiet -> Nothing
    Allow context -> printed ["decision" .= ("allow" :: Text), "context" .= context]
    Deny reason -> printed ["decision" .= ("deny" :: Text), "reason" .= reason]
    Note context -> printed ["context" .= context]
  where
    printed = Just . encode . object
