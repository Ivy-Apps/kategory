-- | What a hook asks the kernel to do.
module Processes.Hooks.Data.Derived.Job (
    Job (..),
    Gate (..),
    Want (..),
    Called (..),
    Spawn (..),
    Bind (..),
    Begin (..),
    End (..),
    Send (..),
    Typed (..),
    LeadSkill (..),
    HookSpawn (..),
    GrownContext (..),
    HookHandback (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Span (Model, Response)
import Engine.Run.Stored.Span qualified as Event (Response (..))
import Facts.Notes.Api (Message)
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event (Recipient)
import Processes.Handover.Api (Tokens)
import Processes.Hooks.Data.Derived.Call (
    Agent,
    Earlier (..),
    Opened,
    Origin,
    Tool,
 )
import Processes.Hooks.Data.Derived.Call qualified as Hook
import Processes.Hooks.Data.Derived.Event (Requests)
import Processes.Hooks.Data.Stored.Denial (Denial, ToolCallId)
import Processes.Hooks.Data.Stored.Observation (
    ErrorKind,
    SessionEndReason,
    WatchdogWait,
 )
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (AgentId, Key, RunId)
import Shared.Stored.Text (Verbatim)

{- | What a hook does: ask the caller's run, bind an agent to its run, route
a call to the agent's run, tell how work begins, end an agent, or record a
send, a blocked call or what the person said.
-}
data Job
    = Asks Want
    | Binds Bind
    | Routes Gate
    | Begins Begin
    | Ends End
    | Sends Send
    | Records Denial
    | -- | What the person said to the session's lead so far, oldest first.
      Saves (NonEmpty Message)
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
    | {- | A step runner's hand-back ('Processes.Hooks.Logic.Role.trackedRole'): its message, who sent it,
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
handed nothing back ("App.Shell.HookAnswer"'s @agentEnded@).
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

{- | What the words typed after a lead skill ask: to take a run over
(@/engineer resume <run>@, or @/10x-engineer resume@ for its newest run), or
a new run's goal, word for word. A take-over is never a goal: its run keeps
the one it started with.
-}
data Typed = Resume | Goal Verbatim
    deriving stock (Eq, Show)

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

-- | A role the lead spawns, as its hook told it ('SpawnRole').
data HookSpawn = HookSpawn
    { role :: Maybe AgentRole
    , origin :: Hook.Origin
    , earlier :: Earlier
    }

-- | A lead's context after a tool's call, as its hook told it ('ContextGrew').
data GrownContext = GrownContext
    { toolCall :: Maybe ToolCallId
    , called :: Called
    , tokens :: Tokens
    }

-- | A step runner's hand-back, as its hook told it ('HandedBack').
data HookHandback = HookHandback
    { message :: Text
    , agent :: Hook.Agent
    , role :: AgentRole
    , usage :: Event.Response
    }
