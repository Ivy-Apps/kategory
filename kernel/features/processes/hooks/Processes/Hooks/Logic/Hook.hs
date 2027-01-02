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
holds ("Processes.Handover.Logic.Spawn", "Processes.Handover.Logic.Drain").
@spawn@ denies, in a run whose spawner starts its spawns, a lead's spawn the ready list does not admit
("App.Ready"'s @admit@), and in any run a verifier whose prompt is not its
brief: it decides and logs that in one write, so
two starts of one slot never both pass. None rewrites a call:
what a hook says is context, a refusal or an error too (fail open and tell);
auto mode denies a call a hook rewrote. Only the lead steers: a subagent's
spawn or question is ignored, but a hand-back, which only a subagent makes. A child run's hand-back is its own
@state@'s to record in its parent's run, so the hook leaves it be.
-}
module Processes.Hooks.Logic.Hook (wants) where

import Control.Applicative ((<|>))
import Control.Monad (guard, mfilter)
import Data.Bifunctor (first)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Processes.Chief.Data.Stored.Event (Recipient (..))
import Processes.Hooks.Data.Derived.Call (
    Agent (..),
    Call (..),
    Earlier (..),
    Tool (..),
 )
import Processes.Hooks.Data.Derived.Event (
    Fields,
    HookEvent (..),
    ToolOutput (..),
    eventName,
    textAt,
 )
import Processes.Hooks.Data.Derived.HookName (HookName (..), hookName)
import Processes.Hooks.Data.Derived.Job (
    Begin (..),
    Bind (..),
    Called (..),
    End (..),
    Gate (..),
    Job (..),
    Send (..),
    Spawn (..),
    Want (..),
 )
import Processes.Hooks.Data.Stored.Denial (Denial (..), ToolCallId)
import Processes.Hooks.Logic.Binding (bindingIn, keyOf)
import Processes.Hooks.Logic.LeadSkill (leadSkill, typedOf)
import Processes.Hooks.Logic.Role (inFlows, isLead, spawnedBegin, trackedRole)
import Run.Table (Steps)
import Shared.Stored.Artifact (absPath)
import Shared.Stored.Id (AgentId (..), Key (Main))
import Shared.Stored.Text (parseVerbatim)
import System.FilePath (normalise, (</>))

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
    MessagesHook -> messagesWants event
  where
    told Undeclared =
        "state-hook " <> hookName hook <> " does not run at " <> eventName event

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
    SessionEnd {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

{- | Every spawn in a run starts a span; only the lead's is a step of its
flow. A spawn an earlier hook denied never runs: a subagent's starts
nothing, and the lead's only logs the run's own refusal, if any.
-}
spawnWants :: Steps -> HookEvent -> Either Undeclared (Maybe Job)
spawnWants steps = \case
    BeforeTool call _ toolCall input model _ origin earlier _ ->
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
    SessionEnd {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

-- | Every subagent's hand-back ends its span; a step runner's is also its run's ('trackedRole').
handbackWants :: Steps -> HookEvent -> Either Undeclared (Maybe Job)
handbackWants steps = \case
    BeforeTool call _ _ input _ response _ _ _ -> Right $ do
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
    SessionEnd {} -> Left Undeclared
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
    SessionEnd {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

routeWants :: HookEvent -> Either Undeclared (Maybe Job)
routeWants = \case
    BeforeTool call tool toolCall input _ _ _ _ _ ->
        Right $ Routes <$> gateOf call tool toolCall input
    SessionStart {} -> Left Undeclared
    AfterTool {} -> Left Undeclared
    AgentStart _ -> Left Undeclared
    PromptExpansion {} -> Left Undeclared
    AgentStop {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    SessionEnd {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

beginWants :: Steps -> HookEvent -> Either Undeclared (Maybe Job)
beginWants steps = \case
    AgentStart call -> Right $ Begins <$> (spawnedBegin steps =<< (.role) =<< call.agent)
    PromptExpansion _ skill args ->
        Right $
            (\typed -> Begins . TypedSkill typed $ typedOf =<< args) <$> leadSkill skill
    BeforeTool _ tool _ input _ _ _ _ _ -> Right $ do
        guard (tool == Skill)
        Begins . CalledSkill <$> (leadSkill =<< textAt "skill" input)
    SessionStart {} -> Left Undeclared
    AfterTool {} -> Left Undeclared
    AgentStop {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    SessionEnd {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared

stopWants :: HookEvent -> Either Undeclared (Maybe Job)
stopWants = \case
    AgentStop call running response message waits requests _ ->
        Right . Just . Ends $
            Stops (keyOf call.agent) running response message waits requests
    AgentError call kind detail ->
        Right . Just . Ends $ Fails (keyOf call.agent) kind detail
    SessionEnd _ reason peak _ -> Right . Just . Ends $ EndsSession reason peak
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
    SessionEnd {} -> Left Undeclared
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
    SessionEnd {} -> Left Undeclared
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
    SessionEnd {} -> Left Undeclared

-- | What only a lead asks of the run: a subagent asks nothing ('isLead').
askedByLead :: Steps -> Maybe Agent -> Want -> Maybe Job
askedByLead steps agent want =
    if isLead steps agent then Just (Asks want) else Nothing

-- | What the person said is the lead's to save: a subagent's event carries none.
messagesWants :: HookEvent -> Either Undeclared (Maybe Job)
messagesWants = \case
    BeforeTool call _ _ _ _ _ _ _ messages -> saves call messages
    AgentStop call _ _ _ _ _ messages -> saves call messages
    SessionEnd call _ _ messages -> saves call messages
    SessionStart {} -> Left Undeclared
    AfterTool {} -> Left Undeclared
    AgentStart {} -> Left Undeclared
    PromptExpansion {} -> Left Undeclared
    AgentError {} -> Left Undeclared
    ToolDenied {} -> Left Undeclared
  where
    saves call messages = Right $ do
        guard (keyOf call.agent == Main)
        Saves <$> nonEmpty messages

-- | The call @route@ weighs, if it is one.
gateOf :: Call -> Tool -> Maybe ToolCallId -> Fields -> Maybe Gate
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
sendOf :: Maybe ToolCallId -> Fields -> ToolOutput -> Maybe Send
sendOf toolCall input (ToolOutput output) = do
    _ <- textAt "msg_id" output
    Send
        <$> toolCall
        <*> (Recipient <$> textAt "to" input)
        <*> (parseVerbatim =<< textAt "message" input)

{- | What a tool's result binds: a shell command that ran @state init@ binds
its caller to the run init printed, a rerun (a resume) again; a spawn links
its subagent to its span, and binds a flow role's worker, which never inits.
A lead spawned (an engineer) binds itself by its own init, in its own
worktree; any other role is no worker of the run, never under its gates.
-}
bindOf ::
    Steps -> Tool -> Maybe ToolCallId -> Fields -> ToolOutput -> Maybe Bind
bindOf steps tool toolCall input (ToolOutput output) = case tool of
    Shell
        | Just command <- textAt "command" input
        , "state init" `Text.isInfixOf` command ->
            BindSelf <$> (bindingIn =<< textAt "stdout" output)
        | otherwise -> Nothing
    Delegate ->
        (\child -> BindSpawned (AgentId child) toolCall worker)
            <$> textAt "agentId" output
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

-- | The file a read, edit or write names, joined to the caller's directory: an absolute one stays as it is.
fileOf :: Call -> Fields -> Maybe FilePath
fileOf call input = (call.cwd </>) . Text.unpack <$> textAt "file_path" input

{- | What a call of this tool with this input ran. A read's file is
normalised, so it equals an artifact's path ('AbsPath'); a @..@ or a
symlink stays as written.
-}
calledOf :: Call -> Tool -> Fields -> Called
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
roleAt :: Fields -> Maybe AgentRole
roleAt input = AgentRole <$> textAt "subagent_type" input
