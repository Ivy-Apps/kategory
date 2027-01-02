-- | The hooks @state-hook@ runs, by name.
module Processes.Hooks.Data.Derived.HookName (
    HookName (..),
    hookName,
    hookPurpose,
) where

import Data.Text (Text)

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
    | MessagesHook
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
    MessagesHook -> "messages"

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
    MessagesHook -> "At a tool, stop or session end: saves what the person said"
