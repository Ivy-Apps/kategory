-- | The calls, agents and jobs the hooks' specs share.
module Processes.Hooks.Testlib.Fixtures (
    reviewLead,
    fixerAgent,
    agentOf,
    called,
    textsOf,
    gave,
    handedBack,
    spawnCall,
    spawnInput,
    explored,
    message,
    claudeOpened,
    claudeModel,
    transcriptFile,
    noRequests,
    hookRequest,
    rateLimited,
    on,
) where

import Data.Aeson (Object, Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Data.Time (DiffTime, UTCTime (..), fromGregorian)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Span (
    Harness (..),
    Model (..),
    Provider (..),
    unreported,
 )
import Facts.Usage.Api (Reported (..))
import Facts.Usage.Api qualified as Usage
import Processes.Hooks.Data.Derived.Call
import Processes.Hooks.Data.Derived.Event
import Processes.Hooks.Data.Derived.Job
import Processes.Hooks.Data.Stored.Denial (ToolCallId (..))
import Processes.Hooks.Data.Stored.Observation (WatchdogWait)
import Processes.Hooks.View.Event (fieldsOf)
import Run.Testlib.ObservationGen (aWait)
import Shared.Stored.Artifact (absPath)
import Shared.Stored.Id (AgentId (..), SessionId (..))
import Shared.Stored.Trigger (StartSource (..))

reviewLead :: Agent
reviewLead = Agent (Just (AgentId "a2")) (Just (AgentRole "review-lead")) Nothing

-- | A fixer, agent @a1@.
fixerAgent :: Agent
fixerAgent = Agent (Just (AgentId "a1")) (Just (AgentRole "fixer")) Nothing

-- | A subagent of this role.
agentOf :: Text -> Agent
agentOf name = Agent (Just (AgentId "a3")) (Just (AgentRole name)) Nothing

-- | A call of session @s@ at @/w@ by this agent, the lead (started as no role) none, in Claude Code.
called :: Maybe Agent -> Call
called agent =
    Call
        { session = Just (SessionId "s")
        , cwd = "/w"
        , caller = maybe (Root Nothing) SpawnedAgent agent
        , harness = Harness "claude-code"
        , transcript = absPath transcriptFile
        , launchDir = absPath "/w"
        }

-- | A tool's raw input, narrowed as the parser narrows it.
textsOf :: Object -> Fields
textsOf = fieldsOf . Object

-- | A tool's raw output, narrowed as the parser narrows it.
gave :: Value -> ToolOutput
gave = ToolOutput . fieldsOf

-- | The review lead's hand-back, its usage unreported.
handedBack :: Want
handedBack = HandedBack "READY" reviewLead (AgentRole "review-lead") unreported

spawnCall :: ToolCallId
spawnCall = ToolCallId "toolu_1"

-- | A spawn's input naming its role and brief.
spawnInput :: Object
spawnInput = KeyMap.fromList [("subagent_type", "Explore"), ("prompt", "find the hooks")]

-- | The span 'spawnInput' starts by 'spawnCall'.
explored :: Spawn
explored = Spawn spawnCall (AgentRole "Explore") "find the hooks" Nothing

message :: Text -> Object
message text = KeyMap.fromList [("message", String text)]

-- | A Claude Code session starting for this reason.
claudeOpened :: StartSource -> Opened
claudeOpened source = Opened source (Just claudeModel)

claudeModel :: Model
claudeModel = Model "claude-opus-5-5" (Just (Provider "anthropic"))

transcriptFile :: FilePath
transcriptFile = "/home/u/.claude/projects/p/s.jsonl"

noRequests :: Requests
noRequests = Requests [] 0

-- | A Claude Code request as a hook reports it, read.
hookRequest :: Reported
hookRequest =
    Reported
        { requestId = "req_011CVabc"
        , time = UTCTime (fromGregorian 2026 12 16) 3600
        , model = "claude-opus-4-5"
        , source = Usage.Hook (Just "high") (Just 5)
        , input = 10
        , cacheRead = 50
        , cacheWrite = 40
        , cacheWrite5m = Just 30
        , cacheWrite1h = Just 10
        , output = 20
        }

-- | 425 attempts rate-limited, the last answered 429, over 3.5 hours.
rateLimited :: WatchdogWait
rateLimited = aWait (on 1091.717) (on 13804.135) 425 429

-- | A time on 2026-12-04, by its seconds since midnight UTC.
on :: DiffTime -> UTCTime
on = UTCTime (fromGregorian 2026 12 4)
