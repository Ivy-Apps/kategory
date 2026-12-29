"""agent-hook-opencode: OpenCode's side of the neutral hook contract.

    agent-hook-opencode <tools.json> <manifest.json>

The harness plugin (plugin/kategory.js) runs it at each OpenCode hook with one
envelope on stdin. It turns the envelope into neutral events, runs their hooks
through the frontend's dispatcher (agent_hook.py), and prints what the plugin
does with the result. `tools.json` is codegen/tools.nix, OpenCode's tools by
their vendor-free name; the manifest is the hooks, each event's in order.

The envelope, one JSON object, for OpenCode 2.5's V2 plugin API. Ids are
OpenCode's session ids:

    hook       before | after | message | idle | ended | failed
    sessionID  the session that called
    rootID     its root session, the lead's: sessionID itself for the lead
    agent      the calling session's agent name, null when not yet known; the
               lead's is the one its first message ran as, the lead's
               `lead_role` on every event of the lead
    directory  OpenCode's instance directory, ctx.location.directory
    before:    tool, args, callID      tool execute.before's tool, input, id
               origin                  "spawner" on an envelope the plugin's
                                       spawner tool sends for a child it starts,
                                       left out on the agent's own call
               history                 the session's earlier shell commands,
                                       oldest first, each as the agent wrote it
               model                   the ModelRef {providerID, id, variant?} of
                                       the session's newest model call, null
                                       when none yet
               agentModels             {agent name: ModelRef}, each agent's
                                       configured model (Agent.Info.model)
    after:     tool, args, callID      tool execute.after's tool, input, id
               origin                  as before's
               status                  "completed" | "error", execute.after's
               result                  on completed: its {output?, content,
                                       metadata?}; a subagent's (and the
                                       spawner's for each child) names the child
                                       as metadata.sessionID
               messages                the session's assistant messages
    message:   first                   whether it is the session's first prompt
                                       this OpenCode process saw
               created                 whether this process saw session.created
               model                   the ModelRef it runs on, null when unknown
    idle:     running                 experimental.idle: the session's
               messages                background children still running, and
                                       its assistant messages
    ended:     metadata                a child's end, session.synthetic's
                                       metadata {source: "subagent", childID,
                                       agent, state: running | completed |
                                       error | cancelled}; the spawner sends the
                                       same for a child it waited on. sessionID
                                       is the parent's
               running                 the parent's children still running
               messages                the child's assistant messages
    failed:    error                   session.execution.failed's error

`messages` is ctx.session.context()'s assistant messages, oldest first, each as
OpenCode gives it plus the model that answered it:

    {id, time: {created, completed?}, model: ModelRef,
     tokens?: {input, output, reasoning, cache: {read, write}},
     content?: [{type: "text", text} | ...]}

Each message with `tokens` and `time.completed` (epoch ms) is one model call:
an in-flight or failed one is no call. A stop lists each call as a request
with OpenCode's own counts, keyed by the message id; a child's stop and
hand-back carry their sum, and an after its context size. A child's hand-back
is the text of its last message.

It prints, for the plugin:

    before:    {deny: str}             the tool fails with that message
             | {args?, context?}       args: the rewritten args, to set in place;
                                       context: for the tool's output
    after:     {context?, rules?}      rules: [{path, text}], the project's
                                       .claude/rules the call loads, each text
                                       wrapped as OpenCode attaches instructions
                                       to a tool result; the plugin appends each
                                       path once per session. A rule that fails
                                       to read is a line of context instead.
    others:    {context?}

An after envelope's rules sit under its `directory`: those with no `paths:`
on any call, and those a read, edit or write's `file_path` matches
(rule_match.py, as Claude Code's "Path-specific rules"). None, and nothing
read, when OPENCODE_DISABLE_PROJECT_CONFIG is on in the environment OpenCode
hands the plugin's spawns: the launch does not trust the checkout.

OpenCode has no hand-back tool: a subagent's last reply is its hand-back. A
child's `ended` envelope in state `completed` becomes the child's `handback`
call and its `agentStop`, as Claude Code sends them; the hand-back names no
call, as no tool call made it. Its `agentStop` names no `final_message`: the
last reply is the hand-back already. A `cancelled` child only stops. An
`error` one gives no event: its own `failed` envelope is its agentError, and
no agentStop follows one. A lead stops when it goes idle, with its requests,
as Claude Code's lead. The session is the root's, so a child's
bindings sit beside its lead's; the child is the agent, named by its own
session id.

Every `subagent` call runs in the background (OpenCode 2.5.1): the lead's own
call reaches the hooks with `run_in_background` true. A subagent's own, whose
child wakes it again when it ends, and the spawner's, which waits on its child,
come with false. Its result names the child as `agentId`. A shell call's
`background` reaches them as `run_in_background`.
A tool call that failed (`status` error) gives no afterTool.

A lead's sessionStart names the model its first message asks for. A spawn's
beforeTool names the model its child runs on as `input.model`, as Claude
Code's `Agent` call does, with its provider: the agent's configured model,
else the spawner's own. That model is the adapter's, never the agent's own
`model` argument, which the hooks do not see and a rewrite keeps.

A shell call's answer always carries its args, the command prefixed with
`export STATE_SESSION=<root>; `: the kernel reads the root session from its
shell, and OpenCode 2.5.1 tells the shell's environment hook no session. The
after envelope's command carries that prefix; the hooks see it without.

A before envelope that hooks deny is one neutral `toolDenied` event per
denying hook, sent after the answer is printed: a hook that fails there changes
neither the answer nor the exit code. A synthesized hand-back sends none, as
nothing was stopped.

Input it cannot read exits 1 with the error on stderr: the plugin lets the call
go on. A hook's own failure is the dispatcher's, and becomes context.
"""

import json
import os
import re
import shlex
import sys
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, replace
from datetime import UTC, datetime, timedelta
from enum import StrEnum
from functools import reduce
from pathlib import Path
from typing import assert_never

from agent_hook import (
    AfterTool,
    Agent,
    AgentError,
    AgentId,
    AgentStart,
    AgentStop,
    Allow,
    BeforeTool,
    ByPlugin,
    Caller,
    CallId,
    ContextSize,
    Denial,
    Deny,
    ErrorKind,
    Event,
    Harness,
    Json,
    JsonObject,
    Manifest,
    Model,
    ModelId,
    Note,
    Origin,
    PromptExpansion,
    ProviderName,
    Request,
    RequestId,
    Role,
    Root,
    SessionEnded,
    SessionId,
    SessionStart,
    Source,
    Spawned,
    Tool,
    ToolDenied,
    ToolName,
    Verdict,
    as_list,
    as_str,
    combine_notes,
    dispatch_note,
    dispatch_verdict,
    guard_denials,
    hooks_for,
    parse_json,
    parse_manifest,
    parse_origin,
    record_denials,
    run_note_hook,
    run_verdict_hook,
)
from rule_match import Loaded, ReadFailure, Rule, load_rules

# OpenCode's tool id -> its vendor-free name.
type ToolNames = Mapping[str, Tool]


@dataclass(frozen=True, slots=True)
class Judged:
    """A tool call to judge. `kept` are the call's own args the hooks do not
    see, which a rewrite hands back to OpenCode as they were."""

    event: BeforeTool
    kept: JsonObject


@dataclass(frozen=True, slots=True)
class ModelCall:
    """One finished model call, an assistant message, in OpenCode's own
    counts: `input` leaves out what the cache read and wrote, `output` the
    reasoning (session.ts getUsage)."""

    id: RequestId
    completed: datetime
    model: ModelId
    input: int
    output: int
    reasoning: int
    cache_read: int
    cache_write: int

    @property
    def context(self) -> int:
        """The tokens of context it sent, as Claude Code's adapter counts
        them: input and cache, not output."""
        return self.input + self.cache_read + self.cache_write


class ChildEnd(StrEnum):
    """A child's state in session.synthetic's metadata, in OpenCode's words."""

    RUNNING = "running"
    COMPLETED = "completed"
    ERROR = "error"
    CANCELLED = "cancelled"


class CallStatus(StrEnum):
    """How a tool call ended, execute.after's `status`."""

    COMPLETED = "completed"
    ERROR = "error"


# What an envelope asks: a tool call to judge, or events the hooks only
# observe. A synthesized hand-back is among the latter: its child has stopped,
# so its verdict comes too late to deny anything.
type Asked = Judged | tuple[Event, ...]

# OpenCode's argument names -> the neutral input's, which are Claude Code's:
# the kernel and the guards read `file_path`, `skill`, `subagent_type`,
# `run_in_background`.
# Keyed by vendor-free tool, as OpenCode has one tool per renamed name.
NEUTRAL_KEYS: Mapping[Tool, Mapping[str, str]] = {
    Tool.READ: {"path": "file_path"},
    Tool.EDIT: {
        "path": "file_path",
        "oldString": "old_string",
        "newString": "new_string",
        "replaceAll": "replace_all",
    },
    Tool.SHELL: {"background": "run_in_background"},
    Tool.WRITE: {"path": "file_path"},
    Tool.SKILL: {"id": "skill"},
    Tool.DELEGATE: {"agent": "subagent_type"},
}

# The keys the adapter sets in a tool's neutral input, never the agent's: the
# agent's own argument of that name is hidden from the hooks and kept on a
# rewrite (Judged.kept), the adapter's hands back to no one.
ADDED_KEYS: Mapping[Tool, frozenset[str]] = {
    Tool.DELEGATE: frozenset({"model", "run_in_background"})
}

HARNESS = Harness("opencode")

# A header of the patch tool's patch (OpenCode 2.5.1, tool/patch.ts): the file
# it adds, updates, deletes or moves one to. Every other line of a hunk
# starts with a space, +, - or @@, so none is a header.
PATCH_FILE = re.compile(
    r"^\*\*\* (?:Add File|Update File|Delete File|Move to):(.*)$", re.MULTILINE
)

# How OpenCode 2.5.1 names the failure of a session's execution
# (session.execution.failed's `error.type`) -> the neutral kind. Any other is
# unknown.
OPENCODE_ERRORS: Mapping[str, ErrorKind] = {
    "provider.rate-limit": ErrorKind.RATE_LIMITED,
    "provider.auth": ErrorKind.AUTH_FAILED,
    "provider.go-access": ErrorKind.AUTH_FAILED,
    "provider.quota": ErrorKind.ACCOUNT_BLOCKED,
    "provider.free-limit": ErrorKind.ACCOUNT_BLOCKED,
    "provider.budget-limit": ErrorKind.ACCOUNT_BLOCKED,
    "provider.model-budget-limit": ErrorKind.ACCOUNT_BLOCKED,
    "provider.go-limit": ErrorKind.ACCOUNT_BLOCKED,
    "provider.chatgpt-limit": ErrorKind.ACCOUNT_BLOCKED,
    "provider.chatgpt-workspace-limit": ErrorKind.ACCOUNT_BLOCKED,
    "provider.invalid-request": ErrorKind.INVALID_REQUEST,
    "provider.unsupported-operation": ErrorKind.INVALID_REQUEST,
    "provider.internal": ErrorKind.SERVER_ERROR,
    "output-limit": ErrorKind.OUTPUT_LIMIT,
}

EPOCH = datetime(1970, 1, 1, tzinfo=UTC)


def main() -> None:
    try:
        tools_path, manifest_path = sys.argv[1:]
        tools = parse_tools(Path(tools_path).read_text())
        manifest = parse_manifest(Path(manifest_path).read_text())
        payload = parse_json(sys.stdin.read())
        asked = parse_opencode(payload, tools)
    except ValueError as error:
        sys.exit(f"agent-hook-opencode: {error}")
    disabled = project_config_disabled(
        os.environ.get("OPENCODE_DISABLE_PROJECT_CONFIG")
    )
    rules = project_rules(payload, asked, disabled=disabled)
    output, denials = answer(manifest, asked, rules)
    print(json.dumps(output), flush=True)
    record_denials(manifest, lambda: denied_events(asked, payload, denials))


def answer(
    manifest: Manifest, asked: Asked, rules: Loaded
) -> tuple[JsonObject, tuple[Denial, ...]]:
    """The plugin's answer, and each hook's deny it joins into one. `rules`
    ride on the answer to the events an envelope observes; a before envelope
    loads none (project_rules)."""
    match asked:
        case Judged(event=event) as judged:
            verdict, denials = dispatch_verdict(
                hooks_for(manifest, event), event, run_verdict_hook
            )
            return verdict_to_opencode(verdict, judged), denials
        case tuple() as events:
            observed = reduce(
                combine_notes,
                (observe(manifest, event) for event in events),
                Note(),
            )
            told = note_to_opencode(
                combine_notes(observed, failures_note(rules.failures))
            ) | rules_to_opencode(rules.rules)
            return told, ()


def denied_events(
    asked: Asked, payload: Json, denials: Sequence[Denial]
) -> tuple[ToolDenied, ...]:
    """The toolDenied events of the call `payload` asks for."""
    match asked:
        case Judged(event=event):
            match payload:
                case {"tool": str(tool)}:
                    return guard_denials(event, ToolName(tool), denials)
                case _:
                    raise ValueError("a before envelope names no tool")
        case tuple():
            return ()
        case _:
            assert_never(asked)


def project_config_disabled(value: str | None) -> bool:
    """Whether OPENCODE_DISABLE_PROJECT_CONFIG is on, read as OpenCode 1.19.6
    reads it (core/src/flag/flag.ts truthy): "1" or "true", any case."""
    return value is not None and value.lower() in {"1", "true"}


def project_rules(payload: Json, asked: Asked, *, disabled: bool) -> Loaded:
    """The .claude/rules under an after envelope's directory that its call
    loads. The tool's result, which the plugin appends them to, comes last.
    None, unread, when the launch skips the project's config: the checkout is
    not trusted, so not even a failure to read one is told."""
    match disabled, payload, asked:
        case (
            False,
            {"hook": "after", "directory": str(directory)},
            (*_, AfterTool() as ran),
        ):
            return load_rules(Path(directory), touched_file(ran))
        case _:
            return Loaded([], [])


def touched_file(ran: AfterTool) -> str | None:
    match ran.tool:
        case Tool.READ | Tool.EDIT | Tool.WRITE:
            file_path = ran.input.get("file_path")
            return file_path if isinstance(file_path, str) else None
        case (
            Tool.SHELL
            | Tool.DELEGATE
            | Tool.HANDBACK
            | Tool.WEB
            | Tool.SKILL
            | Tool.STOP_AGENT
            | Tool.CONTINUE_AGENT
            | Tool.OTHER
        ):
            return None


def observe(manifest: Manifest, event: Event) -> Note:
    """What the parent is told of an event it only observes. Nothing of a
    stop, as Claude's adapter, nor of a synthesized hand-back, whose context
    is for a child that has already stopped."""
    hooks = hooks_for(manifest, event)
    match event:
        case BeforeTool():
            _ = dispatch_verdict(hooks, event, run_verdict_hook)
            return Note()
        # OpenCode 2.5.1 sends no sessionEnded (docs/KATEGORY.md).
        case AgentStop() | AgentError() | SessionEnded():
            _ = dispatch_note(hooks, event, run_note_hook)
            return Note()
        case SessionStart() | AfterTool() | AgentStart() | PromptExpansion():
            return dispatch_note(hooks, event, run_note_hook)
        # No envelope parses to one: OpenCode has no hook for its own denials.
        case ToolDenied():
            return Note()


def parse_tools(text: str) -> ToolNames:
    """Inverts the table: each OpenCode tool belongs to one vendor-free name. A
    name OpenCode has no tool for is null."""
    match parse_json(text):
        case dict() as table:
            return {
                as_str(tool): Tool(name)
                for name, entry in table.items()
                for tool in table_tools(entry)
            }
        case _:
            raise ValueError("the tool table is not a JSON object")


def table_tools(entry: Json) -> list[Json]:
    match entry:
        case None:
            return []
        case {"tools": tools}:
            return as_list(tools)
        case _:
            raise ValueError(f"not a tool table entry: {entry!r}")


def parse_opencode(payload: Json, tools: ToolNames) -> Asked:
    match payload:
        case {"directory": str(directory)}:
            session, caller = parse_caller(payload)
            cwd = Path(directory)
        case _:
            raise ValueError("the envelope is no object with a directory")
    match payload:
        case {
            "hook": "before",
            "tool": str(name),
            "args": dict() as args,
            "callID": str(call),
            "history": list() as history,
            "model": model,
            "agentModels": dict() as agent_models,
        }:
            tool = vendor_free(tools, name)
            origin = parse_origin(payload.get("origin"))
            called = BeforeTool(
                session,
                tool_cwd(cwd, tool, args),
                caller,
                tool,
                neutral_input(tool, args, origin, caller),
                tuple(as_str(command) for command in history)
                if tool == Tool.SHELL
                else (),
                harness=HARNESS,
                call=CallId(call),
                origin=origin,
            )
            spawned = spawned_model(
                tool, args.get("agent"), agent_models, model_ref(model)
            )
            return Judged(with_model(called, spawned), hidden_args(tool, args))
        case {
            "hook": "after",
            "tool": str(name),
            "args": dict() as args,
            "callID": str(call),
            "status": str(status),
            "messages": list() as messages,
        }:
            tool = vendor_free(tools, name)
            unprefixed = without_session(tool, args, session)
            ran = AfterTool(
                session,
                tool_cwd(cwd, tool, unprefixed),
                caller,
                tool,
                neutral_input(
                    tool, unprefixed, parse_origin(payload.get("origin")), caller
                ),
                None,
                context_size(model_calls(messages)),
                harness=HARNESS,
                call=CallId(call),
            )
            # An unknown status is refused here: CallStatus raises ValueError.
            return tool_ran(ran, CallStatus(status), payload.get("result"))
        case {
            "hook": "message",
            "first": bool(first),
            "created": bool(created),
            "model": model,
        }:
            return started(
                session, cwd, caller, model_ref(model), first=first, created=created
            )
        case {
            "hook": "ended",
            "metadata": {
                "source": "subagent",
                "childID": str(child),
                "agent": agent,
                "state": str(state),
            },
            "running": list() as running,
            "messages": list() as messages,
        }:
            return child_ended(
                session,
                cwd,
                Agent(AgentId(child), optional_role(agent)),
                # An unknown state is refused here: ChildEnd raises ValueError.
                ChildEnd(state),
                running_ids(running),
                messages,
            )
        case {"hook": "failed", "error": error}:
            kind, detail = execution_error(error)
            return (AgentError(session, cwd, caller, kind, detail, harness=HARNESS),)
        case {
            "hook": "idle",
            "running": list() as running,
            "messages": list() as messages,
        }:
            return idled(
                session, cwd, caller, running_ids(running), model_calls(messages)
            )
        case _:
            kinds = "before, after, message, idle, ended or failed"
            raise ValueError(f"not a {kinds} envelope with its fields")


def tool_ran(ran: AfterTool, status: CallStatus, result: Json) -> tuple[Event, ...]:
    """A failed call ran nothing the hooks follow."""
    match status:
        case CallStatus.ERROR:
            return ()
        case CallStatus.COMPLETED:
            return (replace(ran, output=tool_output(ran.tool, result)),)


def tool_output(tool: Tool, result: Json) -> JsonObject:
    """A completed call's result as the kernel reads it: a shell's `stdout`,
    a spawn's `agentId`, any other tool's OpenCode's own."""
    match tool:
        case Tool.SHELL:
            match result:
                case {"content": list() as content}:
                    return {"stdout": content_text(content)}
                case _:
                    raise ValueError(f"not a {tool} call's result: {result!r}")
        case Tool.DELEGATE:
            match result:
                case {"metadata": {"sessionID": str(child)}}:
                    return {"agentId": child}
                case _:
                    raise ValueError(f"not a {tool} call's result: {result!r}")
        case (
            Tool.READ
            | Tool.EDIT
            | Tool.WRITE
            | Tool.HANDBACK
            | Tool.WEB
            | Tool.SKILL
            | Tool.STOP_AGENT
            | Tool.CONTINUE_AGENT
            | Tool.OTHER
        ):
            match result:
                case dict():
                    return result
                case _:
                    raise ValueError(f"not a {tool} call's result: {result!r}")


def content_text(content: list[Json]) -> str:
    """The text parts of OpenCode's Content list, in order."""
    return "\n".join(text for part in content for text in part_text(part))


def part_text(part: Json) -> list[str]:
    match part:
        case {"type": "text", "text": str(text)}:
            return [text]
        case _:
            return []


def parse_caller(payload: JsonObject) -> tuple[SessionId, Caller]:
    """The neutral session is the root's. The lead is the root, of the agent
    it runs as from its first message on (`opencode run --agent`, else the
    default one); a child is the agent its own session id names, of the role
    its agent name gives."""
    match payload:
        case {"sessionID": str(own), "rootID": str(root), "agent": str(role)} if (
            own == root
        ):
            return SessionId(root), Root(Role(role))
        case {"sessionID": str(own), "rootID": str(root)} if own == root:
            return SessionId(root), Root(None)
        case {"sessionID": str(own), "rootID": str(root), "agent": str(role)}:
            return SessionId(root), Spawned(Agent(AgentId(own), Role(role)))
        case {"sessionID": str(own), "rootID": str(root), "agent": None}:
            return SessionId(root), Spawned(Agent(AgentId(own), None))
        case _:
            raise ValueError("the envelope names no sessionID, rootID and agent")


def vendor_free(tools: ToolNames, name: str) -> Tool:
    return tools.get(name, Tool.OTHER)


def tool_cwd(cwd: Path, tool: Tool, args: JsonObject) -> Path:
    """Where the call runs: a shell call's `workdir`, relative to the instance
    directory, else that directory. The kernel tells a run by it."""
    match tool:
        case Tool.SHELL:
            match args.get("workdir"):
                case str(workdir):
                    return cwd / workdir
                case _:
                    return cwd
        case (
            Tool.READ
            | Tool.EDIT
            | Tool.WRITE
            | Tool.DELEGATE
            | Tool.HANDBACK
            | Tool.WEB
            | Tool.SKILL
            | Tool.STOP_AGENT
            | Tool.CONTINUE_AGENT
            | Tool.OTHER
        ):
            return cwd


def neutral_input(
    tool: Tool, args: JsonObject, origin: Origin, caller: Caller
) -> JsonObject:
    named = renamed(args, NEUTRAL_KEYS.get(tool, {}))
    match tool:
        case Tool.EDIT:
            match args.get("patchText"):
                case str(patch):
                    return named | patched_file(patch)
                case _:
                    return named
        case Tool.DELEGATE:
            shown = {k: v for k, v in named.items() if k not in ADDED_KEYS[tool]}
            return shown | {"run_in_background": returns_at_once(origin, caller)}
        case (
            Tool.SHELL
            | Tool.READ
            | Tool.WRITE
            | Tool.HANDBACK
            | Tool.WEB
            | Tool.SKILL
            | Tool.STOP_AGENT
            | Tool.CONTINUE_AGENT
            | Tool.OTHER
        ):
            return named


def returns_at_once(origin: Origin, caller: Caller) -> bool:
    """Whether a subagent call returns while its child runs, as Claude's
    background spawn, whose child dies at its caller's hand-back. OpenCode
    2.5.1's subagent tool always returns at once, but a child's own child
    outlives its report and wakes it again (session/background.ts), so the
    child waits on it, as on Claude's foreground spawn, and its spawn goes on
    as on 1.19.6. The spawner waits on the child it starts."""
    match origin, caller:
        case Origin.AGENT, Root():
            return True
        case Origin.AGENT, Spawned():
            return False
        case Origin.SPAWNER, _:
            return False


def hidden_args(tool: Tool, args: JsonObject) -> JsonObject:
    """The call's own args under a name the adapter sets in the neutral input."""
    added = ADDED_KEYS.get(tool, frozenset())
    return {key: value for key, value in args.items() if key in added}


# How the answer to a shell call sets the root session in its shell. The
# kernel's own STATE_SESSION; shlex quotes it as POSIX sh reads it.
def session_export(session: SessionId) -> str:
    return f"export STATE_SESSION={shlex.quote(session)}; "


def without_session(tool: Tool, args: JsonObject, session: SessionId) -> JsonObject:
    """A shell call's args as the agent wrote them: the plugin ran the command
    the before answer prefixed."""
    match tool:
        case Tool.SHELL:
            match args.get("command"):
                case str(command):
                    prefix = session_export(session)
                    return args | {"command": command.removeprefix(prefix)}
                case _:
                    return args
        case (
            Tool.READ
            | Tool.EDIT
            | Tool.WRITE
            | Tool.DELEGATE
            | Tool.HANDBACK
            | Tool.WEB
            | Tool.SKILL
            | Tool.STOP_AGENT
            | Tool.CONTINUE_AGENT
            | Tool.OTHER
        ):
            return args


def patched_file(patch: str) -> JsonObject:
    """The patch tool, OpenCode's edit on gpt- models, as the `file_path` the
    kernel gates an edit by: the one file its patch changes. A patch naming
    several has none, which the kernel takes for a file outside the
    architect's notes dir. A hook's rewrite of it reaches OpenCode as a
    `path` the patch tool ignores."""
    files = {str(found[1]).strip() for found in PATCH_FILE.finditer(patch)} - {""}
    match sorted(files):
        case [file]:
            return {"file_path": file}
        case _:
            return {}


def renamed(fields: JsonObject, names: Mapping[str, str]) -> JsonObject:
    return {names.get(key, key): value for key, value in fields.items()}


def running_ids(running: list[Json]) -> tuple[AgentId, ...]:
    return tuple(AgentId(as_str(child)) for child in running)


def optional_role(agent: Json) -> Role | None:
    """An agent name, if OpenCode has told it."""
    match agent:
        case str(role):
            return Role(role)
        case _:
            return None


def spawned_model(
    tool: Tool, agent: Json, agent_models: JsonObject, spawner: Model | None
) -> Model | None:
    """The model a spawn's child runs on: its agent's configured model, else
    the spawner's. None for any other tool. An agent's own `model` argument
    is not followed: kategory's roles each name their model."""
    match tool:
        case Tool.DELEGATE:
            match agent:
                case str(role):
                    configured = model_ref(agent_models.get(role))
                    return spawner if configured is None else configured
                case _:
                    return None
        case (
            Tool.SHELL
            | Tool.READ
            | Tool.EDIT
            | Tool.WRITE
            | Tool.HANDBACK
            | Tool.WEB
            | Tool.SKILL
            | Tool.STOP_AGENT
            | Tool.CONTINUE_AGENT
            | Tool.OTHER
        ):
            return None


def with_model(called: BeforeTool, model: Model | None) -> BeforeTool:
    match model:
        case None:
            return called
        case Model(name=name, provider=provider):
            return replace(
                called, input=called.input | {"model": name}, provider=provider
            )


def model_ref(ref: Json) -> Model | None:
    """A model as OpenCode 2.5.1 names it, a ModelRef {providerID, id,
    variant?}. The variant is a setting of the model, not another model."""
    match ref:
        case None:
            return None
        case {"providerID": str(provider), "id": str(name)} if provider and name:
            return Model(ModelId(name), ProviderName(provider))
        case _:
            raise ValueError(f"not a model: {ref!r}")


def started(  # noqa: PLR0913 - each a fact of the message that starts it
    session: SessionId,
    cwd: Path,
    caller: Caller,
    model: Model | None,
    *,
    first: bool,
    created: bool,
) -> tuple[Event, ...]:
    """A session's first message starts it: the lead's session, or a child. A
    lead this process did not see created was resumed. OpenCode has no hook
    after a compaction, so no start is a compact one. Its hooks name no
    transcript."""
    match first, caller:
        case False, _:
            return ()
        case True, Root():
            source = Source.STARTUP if created else Source.RESUME
            return (SessionStart(session, cwd, caller, source, HARNESS, None, model),)
        case True, Spawned(agent=agent):
            return (AgentStart(session, cwd, agent, harness=HARNESS),)


def idled(
    session: SessionId,
    cwd: Path,
    caller: Caller,
    running: tuple[AgentId, ...],
    calls: Sequence[ModelCall],
) -> tuple[Event, ...]:
    """Only the lead going idle is a stop: a child stops when its end reaches
    its parent (child_ended). The lead's stop names its requests, as Claude
    Code's does."""
    match caller:
        case Root():
            return (
                AgentStop(
                    session,
                    cwd,
                    caller,
                    running,
                    harness=HARNESS,
                    requests=plugin_requests(calls),
                ),
            )
        case Spawned():
            return ()


# ---- Model calls ---------------------------------------------------------------------


def model_calls(messages: list[Json]) -> list[ModelCall]:
    return [call for message in messages for call in model_call(message)]


def model_call(message: Json) -> list[ModelCall]:
    """A message with tokens and a completion time is a call; an in-flight or
    failed one, which lacks either, is none yet. One with both that does not
    read is refused."""
    match message:
        case {
            "id": str(id_),
            "time": {"completed": int(completed)},
            "model": model,
            "tokens": {
                "input": int(sent),
                "output": int(output),
                "reasoning": int(reasoning),
                "cache": {"read": int(read), "write": int(write)},
            },
        }:
            match model_ref(model):
                case None:
                    raise ValueError(f"a model call names no model: {message!r}")
                case Model(name=name):
                    return [
                        ModelCall(
                            RequestId(id_),
                            EPOCH + timedelta(milliseconds=completed),
                            name,
                            sent,
                            output,
                            reasoning,
                            read,
                            write,
                        )
                    ]
        case {"id": str(), "time": dict() as time} if (
            "tokens" not in message or "completed" not in time
        ):
            return []
        case _:
            raise ValueError(f"not an assistant message: {message!r}")


def plugin_requests(calls: Sequence[ModelCall]) -> tuple[Request, ...]:
    """Each call as a request with OpenCode's own counts: the kernel
    normalizes them."""
    return tuple(
        Request(
            call.id,
            call.completed,
            call.model,
            ByPlugin(),
            call.input,
            call.cache_read,
            call.cache_write,
            call.output,
            reasoning=call.reasoning,
        )
        for call in calls
    )


def context_size(calls: Sequence[ModelCall]) -> ContextSize | None:
    """The context the newest finished call sent, and the one before it. The
    call whose tool this is may still be in flight, so this can lag it by
    one: OpenCode counts a message's tokens only once it completes."""
    *_, previous, newest = [None, None, *(call.context for call in calls)]
    match newest:
        case None:
            return None
        case int():
            return ContextSize(newest, previous)


# ---- A child's end -----------------------------------------------------------------


def child_ended(  # noqa: PLR0913 - each a fact of the envelope its events carry
    session: SessionId,
    cwd: Path,
    child: Agent,
    state: ChildEnd,
    running: tuple[AgentId, ...],
    messages: list[Json],
) -> tuple[Event, ...]:
    """A completed child's hand-back, its last reply, and its stop; a
    cancelled one's stop, which carries its requests. The child is running no more, whatever the plugin last
    saw. A running one has not ended; a failed one's agentError comes in its
    own failed envelope."""
    still = tuple(agent for agent in running if agent != child.id)
    calls = model_calls(messages)
    caller = Spawned(child)
    stopped = AgentStop(
        session,
        cwd,
        caller,
        still,
        harness=HARNESS,
        requests=plugin_requests(calls),
    )
    match state:
        # Known gap: a failed child's successful calls store no rows. Its
        # agentError carries no requests by contract, as Claude Code's
        # StopFailure does not, and no agentStop may follow it.
        case ChildEnd.RUNNING | ChildEnd.ERROR:
            return ()
        case ChildEnd.COMPLETED:
            handback = BeforeTool(
                session,
                cwd,
                caller,
                Tool.HANDBACK,
                {"message": last_reply(messages)},
                harness=HARNESS,
            )
            return (handback, stopped)
        case ChildEnd.CANCELLED:
            return (stopped,)
        case _:
            assert_never(state)


def last_reply(messages: list[Json]) -> str:
    """The text of the last message, "" when there is none."""
    match messages:
        case [*_, {"content": list() as content}]:
            return content_text(content)
        case _:
            return ""


def execution_error(error: Json) -> tuple[ErrorKind, str]:
    """session.execution.failed's error as its kind and its message."""
    match error:
        case {"type": str(kind), "message": str(message)}:
            return OPENCODE_ERRORS.get(kind, ErrorKind.UNKNOWN), message
        case {"type": str(kind)}:
            return OPENCODE_ERRORS.get(kind, ErrorKind.UNKNOWN), ""
        case _:
            return ErrorKind.UNKNOWN, ""


# ---- The plugin's output ------------------------------------------------------------


def verdict_to_opencode(verdict: Verdict, judged: Judged) -> JsonObject:
    """A deny's message is all the model sees of the call, so it carries the
    context too. A rewrite comes back in OpenCode's argument names; a shell
    call's args always come back, to set the root session."""
    match verdict:
        case Deny(reason=reason, context=context):
            return {"deny": reason if context is None else f"{reason}\n\n{context}"}
        case Allow(context=context, updated_input=updated):
            return rewritten(judged, updated) | note_to_opencode(Note(context))


def rewritten(judged: Judged, updated: JsonObject | None) -> JsonObject:
    event = judged.event
    match event.tool:
        case Tool.SHELL:
            shell = opencode_args(
                event.input if updated is None else updated, Tool.SHELL
            )
            return {"args": session_set(shell, event.session)}
        case (
            Tool.READ
            | Tool.EDIT
            | Tool.WRITE
            | Tool.DELEGATE
            | Tool.HANDBACK
            | Tool.WEB
            | Tool.SKILL
            | Tool.STOP_AGENT
            | Tool.CONTINUE_AGENT
            | Tool.OTHER
        ) as tool:
            match updated:
                case None:
                    return {}
                case dict():
                    return {"args": opencode_args(updated, tool) | judged.kept}


def session_set(args: JsonObject, session: SessionId) -> JsonObject:
    match args.get("command"):
        case str(command):
            return args | {"command": session_export(session) + command}
        case _:
            return args


def opencode_args(updated: JsonObject, tool: Tool) -> JsonObject:
    back = {neutral: key for key, neutral in NEUTRAL_KEYS.get(tool, {}).items()}
    added = ADDED_KEYS.get(tool, frozenset())
    return renamed({k: v for k, v in updated.items() if k not in added}, back)


def note_to_opencode(note: Note) -> JsonObject:
    match note.context:
        case None:
            return {}
        case context:
            return {"context": context}


def failures_note(failures: list[ReadFailure]) -> Note:
    match failures:
        case []:
            return Note()
        case _:
            return Note(
                "\n".join(
                    f"Rule {failure.path} could not be read: {failure.error}"
                    for failure in failures
                )
            )


def rules_to_opencode(rules: list[Rule]) -> JsonObject:
    match rules:
        case []:
            return {}
        case _:
            return {
                "rules": [
                    {"path": str(rule.path), "text": instructions(rule)}
                    for rule in rules
                ]
            }


def instructions(rule: Rule) -> str:
    """As OpenCode 1.19.6 attaches an AGENTS.md to a read's result
    (tool/read.ts, session/instruction.ts)."""
    return (
        f"<system-reminder>\nInstructions from: {rule.path}\n{rule.text}\n"
        "</system-reminder>"
    )


if __name__ == "__main__":
    main()
