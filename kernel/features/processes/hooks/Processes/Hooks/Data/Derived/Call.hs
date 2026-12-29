-- | Who makes a hook's call, and the tool it calls.
module Processes.Hooks.Data.Derived.Call (
    Call (..),
    Caller (..),
    ToolCallId (..),
    Origin (..),
    originName,
    Earlier (..),
    Agent (..),
    Tool (..),
    toolName,
    Opened (..),
) where

import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole)
import Engine.Run.Stored.Span (Harness, Model)
import GHC.Records (HasField (..))
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (AgentId, SessionId)
import Shared.Stored.Trigger (StartSource)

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

{- | The harness's id of one tool call (OpenTelemetry's
@gen_ai.tool.call.id@): a spawn's before and after events share it.
-}
newtype ToolCallId = ToolCallId Text
    deriving stock (Eq, Show)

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
