-- | One event of the neutral hook contract, read.
module Processes.Hooks.Data.Derived.Event (
    HookEvent (..),
    callOf,
    eventName,
    Requests (..),
    Fields (..),
    ToolOutput (..),
    textAt,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Engine.Run.Stored.Span (Model, Response)
import Facts.Notes.Api (Message)
import Facts.Usage.Api (Reported)
import Numeric.Natural (Natural)
import Processes.Handover.Api (Tokens)
import Processes.Hooks.Data.Derived.Call (
    Call,
    Earlier,
    Opened,
    Origin,
    Tool,
 )
import Processes.Hooks.Data.Stored.Denial (DeniedCall, Denier, ToolCallId)
import Processes.Hooks.Data.Stored.Observation (
    ErrorKind,
    SessionEndReason,
    WatchdogWait,
 )
import Shared.Stored.Id (AgentId)

{- | One event of the neutral contract. @history@ and @context@ are required,
never read. A tool's call carries the harness's id of it, when it gives one; a
hand-back and a stop what the agent's own requests got back. A tool's call, a
stop and a session's end carry what the person said to the lead so far, oldest
first: none when a subagent made the event.
-}
data HookEvent
    = SessionStart Call Opened
    | {- | The tool's call, its input, a spawn's model and its provider
      ('Processes.Hooks.View.Event.spawnModel'), what a hand-back's requests got back (none reported
      for any other tool), who made the call, and whether a hook before
      this one denied it.
      -}
      BeforeTool
        Call
        Tool
        (Maybe ToolCallId)
        Fields
        (Maybe Model)
        Response
        Origin
        Earlier
        [Message]
    | {- | The tool's call, its input, its output as the client gave it, and
      the context the agent's newest model call sent, when the client knows it.
      -}
      AfterTool Call Tool (Maybe ToolCallId) Fields ToolOutput (Maybe Tokens)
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
      AgentStop Call [AgentId] Response (Maybe Text) [WatchdogWait] Requests [Message]
    | {- | The caller's request failed for good, of this kind, with the
      harness's error text: it stops with no hand-back, and no 'AgentStop'
      follows.
      -}
      AgentError Call ErrorKind Text
    | {- | The caller's session ended, and why, with the most context one of
      its main agent's requests sent, when the harness reports it.
      -}
      SessionEnd Call SessionEndReason (Maybe Natural) [Message]
    | {- | The caller's tool call was blocked: the call as the agent asked for
      it, one of its blockers, and that blocker's own text. A call several
      block is one event for each.
      -}
      ToolDenied Call (Maybe ToolCallId) DeniedCall Denier Text
    deriving stock (Eq, Show)

callOf :: HookEvent -> Call
callOf = \case
    SessionStart call _ -> call
    BeforeTool call _ _ _ _ _ _ _ _ -> call
    AfterTool call _ _ _ _ _ -> call
    AgentStart call -> call
    PromptExpansion call _ _ -> call
    AgentStop call _ _ _ _ _ _ -> call
    AgentError call _ _ -> call
    SessionEnd call _ _ _ -> call
    ToolDenied call _ _ _ _ -> call

{- | The model requests an agent's stop reported, and how many of its items
were no request: counted, so an adapter's bug never reads as no usage.
-}
data Requests = Requests {reported :: [Reported], unread :: Natural}
    deriving stock (Eq, Show)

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
    SessionEnd {} -> "sessionEnded"
    ToolDenied {} -> "toolDenied"

{- | A payload's text values, by key. A key left out and one whose value is no
text read the same: absent.
-}
newtype Fields = Fields (Map Text Text)
    deriving stock (Eq, Show)

-- | What a tool gave back: a type of its own, so it never stands in for the tool's input.
newtype ToolOutput = ToolOutput Fields
    deriving stock (Eq, Show)

textAt :: Text -> Fields -> Maybe Text
textAt key (Fields fields) = Map.lookup key fields
