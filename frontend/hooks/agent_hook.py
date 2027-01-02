"""The neutral hook contract, the same for every agent, and the dispatcher.

A hook is a program. It reads one event as JSON on stdin and prints one result
as JSON on stdout, or nothing, which allows:

    stdin:  {event, session, cwd, agent: {id, role, prompt} | null, lead_role,
             harness,
             transcript_path, launch_dir, tool, call, input, output, source,
             request_model, provider_name, origin, history, context,
             skill, running, response_model, final_message, error_type,
             detail, reason, context_peak_tokens, waits, requests, denied,
             denier, messages}
    stdout: beforeTool: {decision: allow | deny, reason, context, updatedInput}
            sessionStart, afterTool, agentStart, promptExpansion: {context}
            agentStop, agentError, sessionEnded, toolDenied: dropped

`agent` is null for the lead; a subagent's `id` is null when its agent gives
none, and its `role` null when its agent names none. Its `prompt` is the text
it was spawned with, the spawner's prompt byte for byte, null when the backend
cannot tell (OpenCode's never can); a wire that leaves it out reads as null.
The kernel binds a spawned agent to its job by it. `lead_role` is the role
the lead's session was started as (Claude Code's `--agent`, OpenCode's
`run --agent`), OpenTelemetry's `gen_ai.agent.name`: null when it was started
as none, and on every event `agent` names, an agentStart and a sessionEnded.
It is no `agent`: the lead stays the lead. `tool` is `other` for a tool the vocabulary has no name for, which
only a hook declared with no tools sees. A backend fills two facts from what
the agent has done so far, so a hook needs no state of its own:

    history: beforeTool: the agent's recent shell commands, oldest first,
             the call under judgement not among them; [] for any other tool
             or when the backend cannot tell
    context: afterTool: {tokens, previous} | null, the tokens of context the
             newest model call sent, and those of the last earlier call that
             ran a tool (null when there is none); null when unknown

Every event names the harness that runs the session (`harness`, its
backend's own constant: `claude-code`, `opencode`) and, as `null` when its
harness gives none, the session's transcript file (`transcript_path`, an
absolute path) and the directory the session was launched in (`launch_dir`,
an absolute path that stays put when the agent's shell changes directory,
OpenTelemetry's `process.working_directory` of the harness). A sessionStart
also names the model it asked for (`request_model`, `null` when none). A
model is named as OpenTelemetry's GenAI conventions do: `request_model` is the
provider's own id of it (`gen_ai.request.model`), never `provider/model`, and
`provider_name` its provider (`gen_ai.provider.name`), `null` when the harness
does not tell it or names no model. A spawn's beforeTool names its agent's
model as Claude Code's `Agent` call does, `input.model`, and its provider as
`provider_name`; every other beforeTool's `provider_name` is `null`. A wire
that leaves `provider_name` out reads as `null`. A beforeTool names who made
the call (`origin`): `agent`, the agent itself, or `spawner`, the harness's
spawner tool starting a spawn for the lead; a wire that leaves it out or
`null` reads as `agent`.

A beforeTool or afterTool names its tool call (`call`, the harness's own id of
it, OpenTelemetry's `gen_ai.tool.call.id`), `null` when the harness gives none:
a spawn's afterTool shares its beforeTool's. A hand-back's beforeTool and an
agentStop name the model that answered the agent's own requests
(`response_model`), the provider's own id of it (`gen_ai.response.model`),
the last one when they name several; `null` when unknown and on every other
beforeTool. A wire that leaves it out reads as `null`. No event carries a
summed token count: the kernel sums an agent's `requests`, and ignores the
`usage` key an older backend still sends.

An agentStop also lists the model requests the agent made (`requests`), one
item per request, the lead's too, [] when the backend cannot tell; a wire
that leaves it out or `null` reads as [], and an item that is no request is
left out, so one bad item never fails the stop. The session and the agent are the
stop's own, so no item names them:

    requests: [{request_id, time, model, source, effort?,
                input_tokens, cache_read_input_tokens,
                cache_write_input_tokens, cache_write_5m_input_tokens?,
                cache_write_1h_input_tokens?, output_tokens,
                reasoning_output_tokens?}]

`request_id` is the provider's own id of the request, `time` when the harness
logged it, UTC as `YYYY-MM-DDTHH:MM:SS.mmmZ`, and `model` the one that
answered. `source` says whose counts they are: `hook`, Claude Code's, or
`plugin`, OpenCode's, which names no `effort`. The counts are the harness's
own: `input_tokens` leaves out what the cache read and wrote,
and Claude Code's `output_tokens` holds the reasoning while OpenCode's leaves
it out. `cache_write_input_tokens` is all the cache wrote, the 5m and 1h ones
its split by lifetime. A key marked `?` is `null` when unknown.

A beforeTool, agentStop and sessionEnded of the lead carry what the person
said in the session (`messages`), oldest first, [] when there is none, for a
subagent and when the backend cannot tell; a wire that leaves it out reads
as []. It is every message so far, so a reader takes each `id` once:

    messages: [{id, text, sent}]

`id` is the harness's own id of the message, `sent` its time as in `waits`.
`text` is as typed, a skill as `/<skill> <args>`, an image as `[image]`.

`agentStart` is a subagent starting, its `agent` never null; `promptExpansion`
is a typed `/skill` expanding into the prompt, `skill` its name. `agentStop`
is an agent stopping, handed back or not, the lead too (`agent` null);
`running` is the ids of the session's background agents still running, which
at a subagent's own stop may still list it, and `waits` the harness's
watchdog waits in the agent's last turn, oldest first, [] when there were
none or the backend cannot tell:

    waits: [{start_time, end_time, attempts, http_response_status_code}]

A wait runs from its first failed attempt (`start_time`) to the reply that
ended it, or its last attempt when none did (`end_time`), both UTC as
`YYYY-MM-DDTHH:MM:SS.mmmZ`. `attempts` counts its failed attempts, at least
1, and `http_response_status_code` is the HTTP status the last one with a
status got. `agentError` is an agent whose
request failed for good, the lead too: no agentStop follows it. Its
`error_type` is one of the vocabulary's `errors`, which a backend maps its
harness's errors to (`unknown` for one it does not know), and `detail` the
harness's error text, "" when it gives none. `sessionEnded` is the session
ending, its `agent` null and its `reason` one of the vocabulary's
`endReasons`, its `context_peak_tokens` that of the session's main agent,
`null` when unknown. None of these has a tool, so none has `tool`, `input` or
`output`.

`toolDenied` is a tool call that was blocked, one event per blocker, its
`call` the call's id and its `reason` that blocker's own text. `denied` is
the call as the agent asked for it, a shell call's whole command or the
harness's own name of any other tool, never that one's input. `denier` is a
beforeTool hook that denied, or the harness's own reviewer: it denied, by
`rule` when it names one, gave no verdict, or could not be reached:

    denied: {type: shell, command} | {type: other, tool_name}
    denier: {type: guard, hook}
            | {type: reviewer, verdict: denied, rule}
            | {type: reviewer, verdict: no_verdict | unavailable}

A sessionStart, afterTool, agentStart or promptExpansion hook only adds
context: the session or subagent has started and the tool has run, so there
is nothing left to deny or rewrite, and a typed skill is the person's own
request, which no hook refuses. Each kind of event has its own result type,
so a deny there cannot even be built. An agentStop, agentError, sessionEnded
or toolDenied hook runs for its effect alone: the agent has stopped, the
session ended, or the agent has its answer, so the backend hands no context
on and what the hook prints is dropped.

An agent's backend translates its own hook format to an `Event`, hands it to
`dispatch_verdict` or `dispatch_note` with the hooks declared for that event,
and translates the result back. Once the agent has its answer, the backend
hands what was denied to `record_denials`. So every backend runs the same
hooks in the same order with the same outcome, whatever its own hooks do with
order or parallelism.

The names an event, tool or source can take are `vocabulary.json`'s, which the
Nix declarations read too; a test holds the enums below to it.
"""

import json
import os
import subprocess
from collections.abc import Callable, Mapping, Sequence
from concurrent.futures import ThreadPoolExecutor
from contextlib import suppress
from dataclasses import dataclass, field, replace
from datetime import UTC, datetime, timedelta
from enum import StrEnum
from functools import reduce
from pathlib import Path
from typing import NewType, cast

# What `json.loads` can return, spelled out because typeshed says Any.
type Json = None | bool | int | float | str | list[Json] | dict[str, Json]
type JsonObject = dict[str, Json]

SessionId = NewType("SessionId", str)
AgentId = NewType("AgentId", str)
Role = NewType("Role", str)
HookName = NewType("HookName", str)
CallId = NewType("CallId", str)
Harness = NewType("Harness", str)
SkillName = NewType("SkillName", str)
ModelId = NewType("ModelId", str)
ProviderName = NewType("ProviderName", str)
RequestId = NewType("RequestId", str)
MessageId = NewType("MessageId", str)
Effort = NewType("Effort", str)
# The harness's own name of a tool, such as WebFetch.
ToolName = NewType("ToolName", str)
# The rule a harness's reviewer denied a call by, in its own words.
RuleName = NewType("RuleName", str)


class EventName(StrEnum):
    SESSION_START = "sessionStart"
    BEFORE_TOOL = "beforeTool"
    AFTER_TOOL = "afterTool"
    AGENT_START = "agentStart"
    PROMPT_EXPANSION = "promptExpansion"
    AGENT_STOP = "agentStop"
    AGENT_ERROR = "agentError"
    SESSION_ENDED = "sessionEnded"
    TOOL_DENIED = "toolDenied"


class Tool(StrEnum):
    SHELL = "shell"
    READ = "read"
    EDIT = "edit"
    WRITE = "write"
    DELEGATE = "delegate"
    HANDBACK = "handback"
    WEB = "web"
    SKILL = "skill"
    STOP_AGENT = "stopAgent"
    CONTINUE_AGENT = "continueAgent"
    OTHER = "other"


class Source(StrEnum):
    """Why a session started: a new one, a resumed one, one just compacted, or
    one a /clear opened in place of the old."""

    STARTUP = "startup"
    RESUME = "resume"
    COMPACT = "compact"
    CLEAR = "clear"


class ErrorKind(StrEnum):
    """Why an agent's request failed, in no harness's words; OpenTelemetry's
    `error.type`."""

    RATE_LIMITED = "rate_limited"
    AUTH_FAILED = "auth_failed"
    ACCOUNT_BLOCKED = "account_blocked"
    INVALID_REQUEST = "invalid_request"
    SERVER_ERROR = "server_error"
    OUTPUT_LIMIT = "output_limit"
    UNKNOWN = "unknown"


class Origin(StrEnum):
    """Who made a tool's call: the agent itself, or the harness's spawner
    tool, which starts a run's spawns for its lead. Only a backend sets it,
    never from the call's input, so no agent can claim the spawner's."""

    AGENT = "agent"
    SPAWNER = "spawner"


class EndReason(StrEnum):
    """Why a session ended: the person cleared it, resumed another, logged out
    or exited, or else."""

    CLEARED = "cleared"
    RESUMED = "resumed"
    LOGGED_OUT = "logged_out"
    EXITED = "exited"
    OTHER = "other"


@dataclass(frozen=True, slots=True)
class Agent:
    """The subagent making the call; the lead is no agent. `id` is None when its
    agent gives none, so such subagents cannot be told apart. `role` is its
    type, None when its agent names none. `prompt` is the text it was spawned
    with, None when its backend cannot tell."""

    id: AgentId | None
    role: Role | None
    prompt: str | None = None


@dataclass(frozen=True, slots=True)
class Root:
    """The lead: the session's own agent, which no agent spawned. `role` is the
    role it was started as (Claude Code's `--agent`, OpenCode's
    `run --agent`), None when it was started as none."""

    role: Role | None


@dataclass(frozen=True, slots=True)
class Spawned:
    """A subagent another agent spawned."""

    agent: Agent


# Who makes an event, the kernel's `Caller = Root | Spawned`. On the wire it
# is two keys: `agent` (null for Root) and `lead_role` (null for Spawned).
type Caller = Root | Spawned


@dataclass(frozen=True, slots=True)
class ContextSize:
    """Tokens of context: what the newest model call sent, and what the last
    earlier call that ran a tool sent, None when there is no such call."""

    tokens: int
    previous: int | None


@dataclass(frozen=True, slots=True)
class ByHook:
    """Counts Claude Code logged, read by its hook: `effort` the level the
    request ran at, None when it names none."""

    effort: Effort | None = None


@dataclass(frozen=True, slots=True)
class ByPlugin:
    """Counts OpenCode reported to its plugin, which names no effort."""


type RequestSource = ByHook | ByPlugin


@dataclass(frozen=True, slots=True)
class Request:
    """One model request's tokens in its harness's own kinds: `input` leaves
    out what the cache read and wrote, `cache_write` is all it wrote and the
    5m and 1h counts its split, each None when unknown. Claude Code's `output`
    holds its `reasoning`, OpenCode's does not. `time` is when the harness
    logged it and `model` the one that answered."""

    id: RequestId
    time: datetime
    model: ModelId
    source: RequestSource
    input: int
    cache_read: int
    cache_write: int
    output: int
    cache_write_5m: int | None = None
    cache_write_1h: int | None = None
    reasoning: int | None = None


@dataclass(frozen=True, slots=True)
class WatchdogWait:
    """The harness retried a failing request from `start` until a reply came
    at `end`: `attempts` failed, at least 1, the last with HTTP `status`, 100
    to 599. `end` is never before `start`. Build it with `watchdog_wait`."""

    start: datetime
    end: datetime
    attempts: int
    status: int


def watchdog_wait(
    start: datetime, end: datetime, attempts: int, status: int
) -> WatchdogWait | None:
    """A wait, unless it ends before it starts, has no attempt or no HTTP
    status (RFC 9110 s15): the kernel refuses any such one."""
    valid = end >= start and attempts >= 1 and 100 <= status <= 599  # noqa: PLR2004 - the RFC's bounds
    return WatchdogWait(start, end, attempts, status) if valid else None


@dataclass(frozen=True, slots=True)
class HumanMessage:
    """What the person said to the lead, as typed."""

    id: MessageId
    text: str
    sent: datetime


@dataclass(frozen=True, slots=True)
class Model:
    """A model a request names: `name` is its provider's own id of it, never
    `provider/model`; `provider` is None when the harness does not tell it."""

    name: ModelId
    provider: ProviderName | None


@dataclass(frozen=True, slots=True)
class SessionStart:
    """A session starts. `transcript` and `launch_dir` are absolute; they and
    `model` are None when the harness gives none. Every other event names
    `harness`, `transcript` and `launch_dir` too, and every event of an agent
    its `caller`."""

    session: SessionId
    cwd: Path
    caller: Caller
    source: Source
    harness: Harness
    transcript: Path | None
    model: Model | None
    launch_dir: Path | None = field(default=None, kw_only=True)


@dataclass(frozen=True, slots=True)
class BeforeTool:
    """A tool is about to run. `call` is the harness's id of the call, None
    when it gives none; `response_model` is a hand-back's: the model that
    answered its requests, None when unknown and for every other tool. `provider` is a spawn's: that of the
    model its `input.model` names, None when the harness does not tell it,
    and for every other tool. A provider
    with no string `input.model` is no wire's: parsing refuses it. `denied`
    says a hook before this one in the dispatcher's chain denied the call, so
    it will not run: the dispatcher sets it, and a wire leaving it out (an
    older adapter) reads False."""

    session: SessionId
    cwd: Path
    caller: Caller
    tool: Tool
    input: JsonObject
    history: tuple[str, ...] = ()
    harness: Harness = field(kw_only=True)
    transcript: Path | None = field(default=None, kw_only=True)
    launch_dir: Path | None = field(default=None, kw_only=True)
    call: CallId | None = field(default=None, kw_only=True)
    response_model: ModelId | None = field(default=None, kw_only=True)
    provider: ProviderName | None = field(default=None, kw_only=True)
    origin: Origin = field(default=Origin.AGENT, kw_only=True)
    denied: bool = field(default=False, kw_only=True)
    messages: tuple[HumanMessage, ...] = field(default=(), kw_only=True)


@dataclass(frozen=True, slots=True)
class AfterTool:
    """A tool ran. `call` is the harness's id of the call, None when it gives
    none."""

    session: SessionId
    cwd: Path
    caller: Caller
    tool: Tool
    input: JsonObject
    output: Json
    context: ContextSize | None = None
    harness: Harness = field(kw_only=True)
    transcript: Path | None = field(default=None, kw_only=True)
    launch_dir: Path | None = field(default=None, kw_only=True)
    call: CallId | None = field(default=None, kw_only=True)


@dataclass(frozen=True, slots=True)
class AgentStart:
    """A subagent starts, before its first model call."""

    session: SessionId
    cwd: Path
    agent: Agent
    harness: Harness = field(kw_only=True)
    transcript: Path | None = field(default=None, kw_only=True)
    launch_dir: Path | None = field(default=None, kw_only=True)


@dataclass(frozen=True, slots=True)
class PromptExpansion:
    """A skill the person typed as `/<skill>` expands into the prompt. `args`
    are the words typed after it, verbatim; None when the harness gives none,
    or they are not the person's own (an MCP prompt's)."""

    session: SessionId
    cwd: Path
    caller: Caller
    skill: SkillName
    args: str | None
    harness: Harness = field(kw_only=True)
    transcript: Path | None = field(default=None, kw_only=True)
    launch_dir: Path | None = field(default=None, kw_only=True)


@dataclass(frozen=True, slots=True)
class AgentStop:
    """An agent stops, the lead when `caller` is Root. `running` is the
    session's background agents still running, maybe the stopping one;
    `response_model` the model that answered its own requests, None when
    unknown; `final_message` its closing
    text, None when it left none or the harness gives none; `waits` the
    watchdog's waits in its last turn, oldest first; `requests` the model
    requests it made, each once. It is no hand-back: a hand-back is a call of
    its own."""

    session: SessionId
    cwd: Path
    caller: Caller
    running: tuple[AgentId, ...]
    harness: Harness = field(kw_only=True)
    transcript: Path | None = field(default=None, kw_only=True)
    launch_dir: Path | None = field(default=None, kw_only=True)
    response_model: ModelId | None = field(default=None, kw_only=True)
    final_message: str | None = field(default=None, kw_only=True)
    waits: tuple[WatchdogWait, ...] = field(default=(), kw_only=True)
    requests: tuple[Request, ...] = field(default=(), kw_only=True)
    messages: tuple[HumanMessage, ...] = field(default=(), kw_only=True)


@dataclass(frozen=True, slots=True)
class AgentError:
    """An agent's request failed for good, the lead's when `caller` is Root: it
    stops with no hand-back, and no AgentStop follows. `detail` is the
    harness's error text, "" when it gives none."""

    session: SessionId
    cwd: Path
    caller: Caller
    kind: ErrorKind
    detail: str
    harness: Harness = field(kw_only=True)
    transcript: Path | None = field(default=None, kw_only=True)
    launch_dir: Path | None = field(default=None, kw_only=True)


@dataclass(frozen=True, slots=True)
class SessionEnded:
    """The session ended. It is no agent's: the wire's `agent` is null.
    `context_peak` is the most context one of its main agent's requests sent,
    None when unknown."""

    session: SessionId
    cwd: Path
    reason: EndReason
    harness: Harness = field(kw_only=True)
    transcript: Path | None = field(default=None, kw_only=True)
    launch_dir: Path | None = field(default=None, kw_only=True)
    context_peak: int | None = field(default=None, kw_only=True)
    messages: tuple[HumanMessage, ...] = field(default=(), kw_only=True)


@dataclass(frozen=True, slots=True)
class ShellCall:
    """A denied shell call: its whole command."""

    command: str


@dataclass(frozen=True, slots=True)
class OtherCall:
    """A denied call of any other tool: its name alone, as its input may hold
    a secret."""

    tool: ToolName


type DeniedCall = ShellCall | OtherCall


@dataclass(frozen=True, slots=True)
class Denied:
    """The reviewer judged the call and refused it, by `rule` when it named
    one."""

    rule: RuleName | None


@dataclass(frozen=True, slots=True)
class NoVerdict:
    """The reviewer ran and gave no verdict on the call."""


@dataclass(frozen=True, slots=True)
class Unavailable:
    """The reviewer could not be reached."""


type ReviewerVerdict = Denied | NoVerdict | Unavailable


@dataclass(frozen=True, slots=True)
class Guard:
    """A beforeTool hook that denied, by its name in the manifest."""

    hook: HookName


@dataclass(frozen=True, slots=True)
class Reviewer:
    """The harness's own reviewer of its agents' calls, such as auto mode."""

    verdict: ReviewerVerdict


type Denier = Guard | Reviewer


@dataclass(frozen=True, slots=True)
class ToolDenied:
    """A tool call was blocked: one event per blocker, `reason` that one's own
    text."""

    session: SessionId
    cwd: Path
    caller: Caller
    denied: DeniedCall
    denier: Denier
    reason: str
    harness: Harness = field(kw_only=True)
    transcript: Path | None = field(default=None, kw_only=True)
    launch_dir: Path | None = field(default=None, kw_only=True)
    call: CallId | None = field(default=None, kw_only=True)


type Event = (
    SessionStart
    | BeforeTool
    | AfterTool
    | AgentStart
    | PromptExpansion
    | AgentStop
    | AgentError
    | SessionEnded
    | ToolDenied
)

# The events `dispatch_note` runs hooks at before the agent is answered. No
# hook can deny one: it adds context, or at an end nothing. ToolDenied is not
# one: its hooks run only after the answer.
type Observed = (
    SessionStart
    | AfterTool
    | AgentStart
    | PromptExpansion
    | AgentStop
    | AgentError
    | SessionEnded
)


@dataclass(frozen=True, slots=True)
class Allow:
    """The call goes on, with its input rewritten when `updated_input` is set."""

    context: str | None = None
    updated_input: JsonObject | None = None


@dataclass(frozen=True, slots=True)
class Deny:
    """The call does not happen."""

    reason: str
    context: str | None = None


# A beforeTool hook's result.
type Verdict = Allow | Deny


@dataclass(frozen=True, slots=True)
class Note:
    """A hook's result at an event it only observes: context for the agent."""

    context: str | None = None


# What a hook prints, whatever its event.
type Result = Verdict | Note


@dataclass(frozen=True, slots=True)
class EveryTool:
    """A hook declared with no tools: it sees every tool's calls."""


@dataclass(frozen=True, slots=True)
class Hook:
    name: HookName
    tools: frozenset[Tool] | EveryTool
    command: tuple[str, ...]


# The declared hooks, each event's in the order they run.
type Manifest = Mapping[EventName, tuple[Hook, ...]]

RESULT_FIELDS = frozenset({"decision", "reason", "context", "updatedInput"})
NOTE_FIELDS = frozenset({"context"})

# The beforeTool hook that saves the person's messages (kernel/hooks.nix).
MESSAGES_HOOK = HookName("state-messages")

# How long each toolDenied hook may run. Claude Code waits for the adapter to
# exit and drops the answer of one past its own hook timeout, 600 s by
# default, so keep this far below it.
RECORD_LIMIT = timedelta(seconds=45)


@dataclass(frozen=True, slots=True)
class Denial:
    """One hook's deny, before the verdicts join: `reason` is its own."""

    hook: HookName
    reason: str


def dispatch_verdict(
    hooks: Sequence[Hook],
    event: BeforeTool,
    run: Callable[[Hook, BeforeTool], Verdict],
) -> tuple[Verdict, tuple[Denial, ...]]:
    """Runs the hooks that match `event` in order and folds their verdicts;
    beside the fold, each deny apart, in order.

    Each hook sees the input the hooks before it rewrote, and whether one of
    them denied the call. A deny does not stop the chain: every hook runs, so
    the agent learns every reason at once rather than one per retry.
    """
    verdict: Verdict = Allow()
    denials: list[Denial] = []
    seen = event
    for hook in hooks:
        if not matches(hook, event):
            continue
        result = run(hook, replace(seen, denied=isinstance(verdict, Deny)))
        verdict = combine_verdicts(verdict, result)
        seen = threaded(seen, result)
        match result:
            case Deny(reason=reason):
                denials.append(Denial(hook.name, reason))
            case Allow():
                pass
    return verdict, tuple(denials)


def dispatch_note(
    hooks: Sequence[Hook], event: Observed, run: Callable[[Hook, Observed], Note]
) -> Note:
    """Runs the hooks that match `event` in order and joins their notes."""
    notes = (run(hook, event) for hook in hooks if matches(hook, event))
    return reduce(combine_notes, notes, Note())


def record_denials(
    manifest: Manifest,
    build: Callable[[], Sequence[ToolDenied]],
    limit: timedelta = RECORD_LIMIT,
) -> None:
    """Runs every toolDenied hook on each event `build` gives, all at once,
    each for at most `limit`. Call it once the answer is flushed.

    It never raises, and drops any fault, `build`'s too: the agent has its
    answer, and an adapter that then exits non-zero would make OpenCode run
    the denied call.
    """
    with suppress(Exception):
        runs = [
            (hook, event) for event in build() for hook in hooks_for(manifest, event)
        ]
        if not runs:
            return
        # A worker per run: a queued one would start past the limit.
        with ThreadPoolExecutor(max_workers=len(runs)) as pool:
            for hook, event in runs:
                # Its fault stays in the future, so it stops no other run.
                _ = pool.submit(run_recorder, hook, event, limit)


def run_recorder(hook: Hook, event: ToolDenied, limit: timedelta) -> None:
    """Runs one toolDenied hook for its effect alone. Its output goes to no
    pipe, which a child it leaves behind could hold open past the limit."""
    _ = subprocess.run(
        hook.command,
        input=emit_event(event),
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
        text=True,
        check=False,
        timeout=limit.total_seconds(),
    )


def guard_denials(
    event: BeforeTool, tool: ToolName, denials: Sequence[Denial]
) -> tuple[ToolDenied, ...]:
    """One event per hook that denied `event`, the call as the agent asked for
    it, before any hook rewrote it. `tool` is the harness's name of its tool."""
    denied = denied_call(event.tool, event.input, tool)
    return tuple(
        ToolDenied(
            event.session,
            event.cwd,
            event.caller,
            denied,
            Guard(denial.hook),
            denial.reason,
            harness=event.harness,
            transcript=event.transcript,
            launch_dir=event.launch_dir,
            call=event.call,
        )
        for denial in denials
    )


def denied_call(tool: Tool, tool_input: JsonObject, name: ToolName) -> DeniedCall:
    """What a denied call tells: a shell call's command, else only `name`, the
    harness's name of the tool."""
    match tool_shape(tool, tool_input):
        case Shell(cmd=command):
            return ShellCall(command)
        case OtherTool():
            return OtherCall(name)


def combine_verdicts(first: Verdict, second: Verdict) -> Verdict:
    """The verdicts' monoid, `Allow()` its identity: deny wins, contexts and
    reasons join in order, and the later rewrite of the input wins."""
    context = joined(first.context, second.context)
    match first, second:
        case Allow(), Allow():
            updated = (
                second.updated_input
                if second.updated_input is not None
                else first.updated_input
            )
            return Allow(context, updated)
        case (Allow(), Deny(reason=reason)) | (Deny(reason=reason), Allow()):
            return Deny(reason, context)
        case Deny(reason=one), Deny(reason=other):
            return Deny(f"{one}\n{other}", context)


def combine_notes(first: Note, second: Note) -> Note:
    """The notes' monoid, `Note()` its identity: contexts join in order."""
    return Note(joined(first.context, second.context))


def joined(first: str | None, second: str | None) -> str | None:
    match first, second:
        case None, _:
            return second
        case _, None:
            return first
        case _:
            return f"{first}\n\n{second}"


def matches(hook: Hook, event: Event) -> bool:
    match event:
        case (
            SessionStart()
            | AgentStart()
            | PromptExpansion()
            | AgentStop()
            | AgentError()
            | SessionEnded()
            | ToolDenied()
        ):
            return True
        case BeforeTool(tool=tool) | AfterTool(tool=tool):
            match hook.tools:
                case EveryTool():
                    return True
                case frozenset() as tools:
                    return tool in tools


def threaded(event: BeforeTool, verdict: Verdict) -> BeforeTool:
    """The event the next hook sees: `event`'s input, as `verdict` rewrote it.
    The provider is that of `input.model`: a rewrite that drops the model
    drops it too."""
    match verdict:
        case Allow(updated_input={"model": str()} as updated):
            return replace(event, input=updated)
        case Allow(updated_input=dict() as updated):
            return replace(event, input=updated, provider=None)
        case Allow() | Deny():
            return event


def run_verdict_hook(hook: Hook, event: BeforeTool) -> Verdict:
    if hook.name == MESSAGES_HOOK and not has_new_message(
        event, state_home(os.environ)
    ):
        return Allow()
    return run_hook(hook, event, parse_verdict, lambda context: Allow(context=context))


def has_new_message(event: BeforeTool, home: Path | None) -> bool:
    """Whether the person's newest message differs from the one the kernel
    marked in the session's bindings (`savedFile`), so no process starts for
    words already saved. With no mark to read, any message is new."""
    match event.messages, home, event.session:
        case (), _, _:
            return False
        case (*_, newest), Path(), str(session):
            mark = home / "state" / "bindings" / session / "saved-main"
            try:
                return mark.read_text(encoding="utf-8").strip() != newest.id
            except (OSError, ValueError):
                return True
        case _:
            return True


def run_note_hook(hook: Hook, event: Observed) -> Note:
    return run_hook(hook, event, parse_note, Note)


def run_hook[R](
    hook: Hook, event: Event, parse: Callable[[str], R], tell: Callable[[str], R]
) -> R:
    """Runs one hook. One that fails, or prints what the contract does not
    allow, never blocks the call: `tell` turns its error into context, so the
    agent learns of it."""
    try:
        done = subprocess.run(
            hook.command,
            input=emit_event(event),
            capture_output=True,
            text=True,
            check=False,
        )
    except OSError as error:
        return tell(told(hook, str(error)))
    if done.returncode != 0:
        lines = done.stderr.strip().splitlines()
        return tell(told(hook, f"exit {done.returncode}: {lines[-1] if lines else ''}"))
    try:
        return parse(done.stdout)
    except ValueError as error:
        return tell(told(hook, f"bad output: {error}"))


def told(hook: Hook, error: str) -> str:
    return f"hook {hook.name}: {error}"


def hooks_for(manifest: Manifest, event: Event) -> tuple[Hook, ...]:
    return manifest.get(event_name(event), ())


def event_name(event: Event) -> EventName:  # noqa: PLR0911 - one return per event
    match event:
        case SessionStart():
            return EventName.SESSION_START
        case BeforeTool():
            return EventName.BEFORE_TOOL
        case AfterTool():
            return EventName.AFTER_TOOL
        case AgentStart():
            return EventName.AGENT_START
        case PromptExpansion():
            return EventName.PROMPT_EXPANSION
        case AgentStop():
            return EventName.AGENT_STOP
        case AgentError():
            return EventName.AGENT_ERROR
        case SessionEnded():
            return EventName.SESSION_ENDED
        case ToolDenied():
            return EventName.TOOL_DENIED


def parse_manifest(text: str) -> Manifest:
    """The declarations Nix wrote: event -> [{name, tools, command}], in order."""
    match parse_json(text):
        case dict() as events:
            return {
                EventName(name): tuple(parse_hook(hook) for hook in as_list(hooks))
                for name, hooks in events.items()
            }
        case _:
            raise ValueError("the manifest is not a JSON object")


def parse_hook(hook: Json) -> Hook:
    match hook:
        case {"name": str(name), "tools": None, "command": [str(), *_] as command}:
            return Hook(HookName(name), EveryTool(), parse_command(command))
        case {"name": str(name), "tools": [*tools], "command": [str(), *_] as command}:
            return Hook(
                HookName(name),
                frozenset(Tool(as_str(tool)) for tool in tools),
                parse_command(command),
            )
        case _:
            raise ValueError(f"not a hook declaration: {hook!r}")


def parse_command(command: list[Json]) -> tuple[str, ...]:
    return tuple(as_str(arg) for arg in command)


def parse_event(text: str) -> Event:  # noqa: PLR0911 - one return per event
    """What a hook reads on stdin. An unknown event, tool or source is an error."""
    match parse_json(text):
        case {
            "event": "sessionStart",
            "session": str(session),
            "cwd": str(cwd),
            "agent": agent,
            "harness": str(harness),
            "transcript_path": transcript,
            "launch_dir": launch_dir,
            "lead_role": lead_role,
            "source": str(source),
            "request_model": model,
        } as wire:
            return SessionStart(
                SessionId(session),
                Path(cwd),
                parse_caller(agent, lead_role),
                Source(source),
                Harness(harness),
                parse_transcript(transcript),
                parse_model(model, wire.get("provider_name")),
                launch_dir=parse_launch_dir(launch_dir),
            )
        case {
            "event": "beforeTool",
            "session": str(session),
            "cwd": str(cwd),
            "agent": agent,
            "harness": str(harness),
            "transcript_path": transcript,
            "launch_dir": launch_dir,
            "lead_role": lead_role,
            "tool": str(tool),
            "call": None | str() as call,
            "input": dict() as tool_input,
            "history": list() as history,
        } as wire:
            return BeforeTool(
                SessionId(session),
                Path(cwd),
                parse_caller(agent, lead_role),
                Tool(tool),
                tool_input,
                tuple(as_str(command) for command in history),
                harness=Harness(harness),
                transcript=parse_transcript(transcript),
                launch_dir=parse_launch_dir(launch_dir),
                call=None if call is None else CallId(call),
                response_model=parse_response_model(wire.get("response_model")),
                provider=parse_spawn_provider(
                    tool_input.get("model"), wire.get("provider_name")
                ),
                origin=parse_origin(wire.get("origin")),
                denied=parse_denied(wire.get("denied")),
                messages=parse_messages(wire.get("messages")),
            )
        case {
            "event": "afterTool",
            "session": str(session),
            "cwd": str(cwd),
            "agent": agent,
            "harness": str(harness),
            "transcript_path": transcript,
            "launch_dir": launch_dir,
            "lead_role": lead_role,
            "tool": str(tool),
            "call": None | str() as call,
            "input": dict() as tool_input,
            "output": output,
            "context": context,
        }:
            return AfterTool(
                SessionId(session),
                Path(cwd),
                parse_caller(agent, lead_role),
                Tool(tool),
                tool_input,
                output,
                parse_context_size(context),
                harness=Harness(harness),
                transcript=parse_transcript(transcript),
                launch_dir=parse_launch_dir(launch_dir),
                call=None if call is None else CallId(call),
            )
        case {
            "event": "agentStart",
            "session": str(session),
            "cwd": str(cwd),
            "agent": agent,
            "harness": str(harness),
            "transcript_path": transcript,
            "launch_dir": launch_dir,
            "lead_role": None,
        }:
            return AgentStart(
                SessionId(session),
                Path(cwd),
                parse_subagent(agent),
                harness=Harness(harness),
                transcript=parse_transcript(transcript),
                launch_dir=parse_launch_dir(launch_dir),
            )
        case {
            "event": "promptExpansion",
            "session": str(session),
            "cwd": str(cwd),
            "agent": agent,
            "harness": str(harness),
            "transcript_path": transcript,
            "launch_dir": launch_dir,
            "lead_role": lead_role,
            "skill": str(skill),
            "args": str() | None as args,
        }:
            return PromptExpansion(
                SessionId(session),
                Path(cwd),
                parse_caller(agent, lead_role),
                SkillName(skill),
                args,
                harness=Harness(harness),
                transcript=parse_transcript(transcript),
                launch_dir=parse_launch_dir(launch_dir),
            )
        case {
            "event": "agentStop",
            "session": str(session),
            "cwd": str(cwd),
            "agent": agent,
            "harness": str(harness),
            "transcript_path": transcript,
            "launch_dir": launch_dir,
            "lead_role": lead_role,
            "running": list() as running,
            "final_message": None | str() as final_message,
            "waits": list() as waits,
        } as wire:
            return AgentStop(
                SessionId(session),
                Path(cwd),
                parse_caller(agent, lead_role),
                tuple(AgentId(as_str(agent_id)) for agent_id in running),
                harness=Harness(harness),
                transcript=parse_transcript(transcript),
                launch_dir=parse_launch_dir(launch_dir),
                response_model=parse_response_model(wire.get("response_model")),
                final_message=final_message,
                waits=tuple(parse_wait(wait) for wait in waits),
                requests=parse_requests(wire.get("requests")),
                messages=parse_messages(wire.get("messages")),
            )
        case {
            "event": "agentError",
            "session": str(session),
            "cwd": str(cwd),
            "agent": agent,
            "harness": str(harness),
            "transcript_path": transcript,
            "launch_dir": launch_dir,
            "lead_role": lead_role,
            "error_type": str(kind),
            "detail": str(detail),
        }:
            return AgentError(
                SessionId(session),
                Path(cwd),
                parse_caller(agent, lead_role),
                ErrorKind(kind),
                detail,
                harness=Harness(harness),
                transcript=parse_transcript(transcript),
                launch_dir=parse_launch_dir(launch_dir),
            )
        case {
            "event": "sessionEnded",
            "session": str(session),
            "cwd": str(cwd),
            "agent": None,
            "harness": str(harness),
            "transcript_path": transcript,
            "launch_dir": launch_dir,
            "lead_role": None,
            "reason": str(reason),
            "context_peak_tokens": peak,
        } as wire:
            return SessionEnded(
                SessionId(session),
                Path(cwd),
                EndReason(reason),
                harness=Harness(harness),
                transcript=parse_transcript(transcript),
                launch_dir=parse_launch_dir(launch_dir),
                context_peak=parse_count(peak),
                messages=parse_messages(wire.get("messages")),
            )
        case {
            "event": "toolDenied",
            "session": str(session),
            "cwd": str(cwd),
            "agent": agent,
            "harness": str(harness),
            "transcript_path": transcript,
            "launch_dir": launch_dir,
            "lead_role": lead_role,
            "call": None | str() as call,
            "denied": denied,
            "denier": denier,
            "reason": str(reason),
        }:
            return ToolDenied(
                SessionId(session),
                Path(cwd),
                parse_caller(agent, lead_role),
                parse_denied_call(denied),
                parse_denier(denier),
                reason,
                harness=Harness(harness),
                transcript=parse_transcript(transcript),
                launch_dir=parse_launch_dir(launch_dir),
                call=None if call is None else CallId(call),
            )
        case _:
            raise ValueError(
                "not a sessionStart, beforeTool, afterTool, agentStart, promptExpansion, agentStop, agentError, sessionEnded or toolDenied event"
            )


def parse_caller(agent: Json, lead_role: Json) -> Caller:
    """The wire's two keys as one caller: the lead names no agent, a subagent
    no lead role."""
    match agent, lead_role:
        case None, None:
            return Root(None)
        case None, str(role):
            return Root(Role(role))
        case _, None:
            return Spawned(parse_subagent(agent))
        case _:
            raise ValueError(f"lead_role {lead_role!r} is no lead's role")


def parse_subagent(agent: Json) -> Agent:
    match agent:
        case {"id": None | str() as agent_id, "role": None | str() as role}:
            match agent.get("prompt"):
                case None | str() as prompt:
                    return Agent(
                        None if agent_id is None else AgentId(agent_id),
                        None if role is None else Role(role),
                        prompt,
                    )
                case prompt:
                    raise ValueError(f"agent prompt {prompt!r} is not a string")
        case _:
            raise ValueError(f"not an agent: {agent!r}")


def parse_transcript(transcript: Json) -> Path | None:
    """A session's transcript file: an absolute, normalised path, or None when
    there is none. The kernel refuses any other, so it is refused here."""
    return optional_abs_path(transcript, "transcript path")


def parse_launch_dir(launch_dir: Json) -> Path | None:
    """The directory the session was launched in, taken as `parse_transcript`
    takes a path."""
    return optional_abs_path(launch_dir, "launch dir")


def optional_abs_path(path: Json, what: str) -> Path | None:
    match path:
        case None:
            return None
        case str() if absolute_normalised(path):
            return Path(path)
        case _:
            raise ValueError(f"not an absolute normalised {what}: {path!r}")


def absolute_normalised(path: str) -> bool:
    """What the kernel's `absPath` takes: an absolute path equal to Haskell
    filepath's `normalise` of it. That collapses `//` and drops a `.` part,
    but keeps a `..` part and a trailing `/`."""
    match path.split("/"):
        case ["", *inner, last]:
            return all(part not in ("", ".") for part in inner) and last != "."
        case _:
            return False


def parse_model(model: Json, provider: Json) -> Model | None:
    """A provider names no model alone: one with no model is an error."""
    match model, parse_provider(provider):
        case None, None:
            return None
        case str(name), named:
            return Model(ModelId(name), named)
        case _:
            raise ValueError(f"not a model and its provider: {model!r}, {provider!r}")


def parse_origin(origin: Json) -> Origin:
    """Left out or null is the agent's own call."""
    match origin:
        case None:
            return Origin.AGENT
        case str():
            return Origin(origin)
        case _:
            raise ValueError(f"origin {origin!r} is not a string")


def parse_denied(denied: Json) -> bool:
    """Left out or null, as an adapter older than the field sends it, is not
    denied."""
    match denied:
        case None:
            return False
        case bool():
            return denied
        case _:
            raise ValueError(f"denied {denied!r} is not a boolean")


def parse_denied_call(denied: Json) -> DeniedCall:
    """Its error never shows the call: a command may hold a secret."""
    match denied:
        case {"type": "shell", "command": str(command)}:
            return ShellCall(command)
        case {"type": "other", "tool_name": str(tool)}:
            return OtherCall(ToolName(tool))
        case _:
            raise ValueError("denied is no shell or other call")


def parse_denier(denier: Json) -> Denier:
    match denier:
        case {"type": "guard", "hook": str(hook)}:
            return Guard(HookName(hook))
        case {"type": "reviewer", "verdict": "denied", "rule": None | str() as rule}:
            return Reviewer(Denied(None if rule is None else RuleName(rule)))
        case {"type": "reviewer", "verdict": "no_verdict"}:
            return Reviewer(NoVerdict())
        case {"type": "reviewer", "verdict": "unavailable"}:
            return Reviewer(Unavailable())
        case _:
            raise ValueError(f"not a denier: {denier!r}")


def parse_spawn_provider(model: Json, provider: Json) -> ProviderName | None:
    """A spawn's provider is that of its `input.model`: one with no model is
    an error. A tool's `input.model` with no provider stays the tool's own."""
    match model, parse_provider(provider):
        case _, None:
            return None
        case str(), named:
            return named
        case _:
            raise ValueError(f"provider_name {provider!r} names no input.model")


def parse_provider(provider: Json) -> ProviderName | None:
    match provider:
        case None:
            return None
        case str(name):
            return ProviderName(name)
        case _:
            raise ValueError(f"provider_name {provider!r} is not a string")


def parse_response_model(model: Json) -> ModelId | None:
    """The model that answered: a non-empty string, or null when unknown."""
    match model:
        case None:
            return None
        case str() if model:
            return ModelId(model)
        case _:
            raise ValueError(f"not a response model: {model!r}")


def parse_wait(wait: Json) -> WatchdogWait:
    match wait:
        case {
            "start_time": str(start),
            "end_time": str(end),
            "attempts": int(attempts),
            "http_response_status_code": int(status),
        } if (
            not isinstance(attempts, bool)
            and not isinstance(status, bool)
            and (
                parsed := watchdog_wait(
                    parse_time(start), parse_time(end), attempts, status
                )
            )
            is not None
        ):
            return parsed
        case _:
            raise ValueError(f"not a watchdog wait: {wait!r}")


def parse_messages(messages: Json) -> tuple[HumanMessage, ...]:
    match messages:
        case None:
            return ()
        case list():
            return tuple(parse_message(message) for message in messages)
        case _:
            raise ValueError(f"not a list of messages: {messages!r}")


def parse_message(message: Json) -> HumanMessage:
    match message:
        case {"id": str(message_id), "text": str(text), "sent": str(sent)} if (
            message_id
        ):
            return HumanMessage(MessageId(message_id), text, parse_time(sent))
        case _:
            raise ValueError(f"not a message: {message!r}")


def parse_requests(requests: Json) -> tuple[Request, ...]:
    """An agentStop's requests: none for a wire that leaves them out. An item
    that is no request is left out, as the kernel does, so one bad item never
    fails the stop. The kernel reads the same wire and counts the bad ones."""
    match requests:
        case None:
            return ()
        case list():
            return tuple(
                request
                for item in requests
                if (request := readable_request(item)) is not None
            )
        case _:
            raise ValueError(f"not a list of requests: {requests!r}")


def readable_request(request: Json) -> Request | None:
    try:
        return parse_request(request)
    except ValueError:
        return None


def parse_request(request: Json) -> Request:
    match request:
        case {
            "request_id": str(request_id),
            "time": str(time),
            "model": str(model),
            "source": source,
        } if request_id and model:
            return Request(
                RequestId(request_id),
                parse_time(time),
                ModelId(model),
                parse_request_source(source, request.get("effort")),
                input=known_count(request.get("input_tokens")),
                cache_read=known_count(request.get("cache_read_input_tokens")),
                cache_write=known_count(request.get("cache_write_input_tokens")),
                output=known_count(request.get("output_tokens")),
                cache_write_5m=parse_count(request.get("cache_write_5m_input_tokens")),
                cache_write_1h=parse_count(request.get("cache_write_1h_input_tokens")),
                reasoning=parse_count(request.get("reasoning_output_tokens")),
            )
        case _:
            raise ValueError(f"not a request: {request!r}")


def parse_request_source(source: Json, effort: Json) -> RequestSource:
    match source, effort:
        case "hook", None:
            return ByHook()
        case "hook", str() if effort:
            return ByHook(Effort(effort))
        case "plugin", None:
            return ByPlugin()
        case _:
            raise ValueError(f"not a request source {source!r} with effort {effort!r}")


# The one form the kernel reads a time in: UTC to the millisecond.
TIME_FORMAT = "%Y-%m-%dT%H:%M:%S.%fZ"


def parse_time(time: str) -> datetime:
    parsed = datetime.strptime(time, TIME_FORMAT).replace(tzinfo=UTC)
    if emit_time(parsed) != time:
        raise ValueError(f"not a UTC time to the millisecond: {time!r}")
    return parsed


def emit_time(time: datetime) -> str:
    """`time` in UTC, cut to the millisecond."""
    utc = time.astimezone(UTC)
    return f"{utc:%Y-%m-%dT%H:%M:%S}.{utc.microsecond // 1000:03d}Z"


def parse_count(count: Json) -> int | None:
    match count:
        case None:
            return None
        case int() if not isinstance(count, bool) and count >= 0:
            return count
        case _:
            raise ValueError(f"not a token count: {count!r}")


def known_count(count: Json) -> int:
    match parse_count(count):
        case None:
            raise ValueError("a token count the request must report is missing")
        case int() as known:
            return known


def parse_context_size(context: Json) -> ContextSize | None:
    match context:
        case None:
            return None
        case {"tokens": int(tokens), "previous": None | int() as previous}:
            return ContextSize(tokens, previous)
        case _:
            raise ValueError(f"not a context size: {context!r}")


def emit_event(event: Event) -> str:  # noqa: PLR0911 - one return per event
    common: JsonObject = {
        "event": event_name(event).value,
        "session": event.session,
        "cwd": str(event.cwd),
        **emit_caller(caller(event)),
        "harness": event.harness,
        "transcript_path": None if event.transcript is None else str(event.transcript),
        "launch_dir": None if event.launch_dir is None else str(event.launch_dir),
    }
    match event:
        case AgentStart():
            return json.dumps(common)
        case AgentError(kind=kind, detail=detail):
            return json.dumps(common | {"error_type": kind.value, "detail": detail})
        case SessionEnded(reason=reason, context_peak=peak, messages=messages):
            return json.dumps(
                common
                | {
                    "reason": reason.value,
                    "context_peak_tokens": peak,
                    "messages": [emit_message(message) for message in messages],
                }
            )
        case ToolDenied(call=call, denied=blocked, denier=denier, reason=text):
            return json.dumps(
                common
                | {
                    "call": call,
                    "denied": emit_denied_call(blocked),
                    "denier": emit_denier(denier),
                    "reason": text,
                }
            )
        case PromptExpansion(skill=skill, args=args):
            return json.dumps(common | {"skill": skill, "args": args})
        case AgentStop(
            running=running,
            response_model=response_model,
            final_message=final_message,
            waits=waits,
            requests=requests,
            messages=messages,
        ):
            return json.dumps(
                common
                | {
                    "running": list(running),
                    "response_model": response_model,
                    "final_message": final_message,
                    "waits": [emit_wait(wait) for wait in waits],
                    "requests": [emit_request(request) for request in requests],
                    "messages": [emit_message(message) for message in messages],
                }
            )
        case SessionStart(source=source, model=model):
            return json.dumps(common | {"source": source.value} | emit_model(model))
        case BeforeTool(
            tool=tool,
            call=call,
            input=tool_input,
            history=history,
            response_model=response_model,
            provider=provider,
            origin=origin,
            denied=denied,
            messages=messages,
        ):
            return json.dumps(
                common
                | {
                    "tool": tool.value,
                    "call": call,
                    "input": tool_input,
                    "history": list(history),
                    "response_model": response_model,
                    "provider_name": provider,
                    "origin": origin.value,
                    "denied": denied,
                    "messages": [emit_message(message) for message in messages],
                }
            )
        case AfterTool(
            tool=tool, call=call, input=tool_input, output=output, context=context
        ):
            return json.dumps(
                common
                | {
                    "tool": tool.value,
                    "call": call,
                    "input": tool_input,
                    "output": output,
                    "context": emit_context_size(context),
                }
            )


def caller(event: Event) -> Caller | None:
    """Who an event is of: a session's end is no agent's."""
    match event:
        case SessionEnded():
            return None
        case AgentStart(agent=agent):
            return Spawned(agent)
        case (
            SessionStart()
            | BeforeTool()
            | AfterTool()
            | PromptExpansion()
            | AgentStop()
            | AgentError()
            | ToolDenied()
        ):
            return event.caller


def emit_model(model: Model | None) -> JsonObject:
    match model:
        case None:
            return {"request_model": None, "provider_name": None}
        case Model(name=name, provider=provider):
            return {"request_model": name, "provider_name": provider}


def emit_caller(caller: Caller | None) -> JsonObject:
    """The wire's `agent` and `lead_role`; both null for no caller."""
    match caller:
        case None:
            return {"agent": None, "lead_role": None}
        case Root(role=role):
            return {"agent": None, "lead_role": role}
        case Spawned(agent=Agent(id=agent_id, role=role, prompt=prompt)):
            return {
                "agent": {"id": agent_id, "role": role, "prompt": prompt},
                "lead_role": None,
            }


def emit_wait(wait: WatchdogWait) -> Json:
    return {
        "start_time": emit_time(wait.start),
        "end_time": emit_time(wait.end),
        "attempts": wait.attempts,
        "http_response_status_code": wait.status,
    }


def emit_message(message: HumanMessage) -> Json:
    return {
        "id": message.id,
        "text": message.text,
        "sent": emit_time(message.sent),
    }


def emit_request(request: Request) -> Json:
    counts: JsonObject = {
        "request_id": request.id,
        "time": emit_time(request.time),
        "model": request.model,
        "input_tokens": request.input,
        "cache_read_input_tokens": request.cache_read,
        "cache_write_input_tokens": request.cache_write,
        "cache_write_5m_input_tokens": request.cache_write_5m,
        "cache_write_1h_input_tokens": request.cache_write_1h,
        "output_tokens": request.output,
        "reasoning_output_tokens": request.reasoning,
    }
    match request.source:
        case ByHook(effort=effort):
            return counts | {"source": "hook", "effort": effort}
        case ByPlugin():
            return counts | {"source": "plugin", "effort": None}


def emit_denied_call(denied: DeniedCall) -> Json:
    match denied:
        case ShellCall(command=command):
            return {"type": "shell", "command": command}
        case OtherCall(tool=tool):
            return {"type": "other", "tool_name": tool}


def emit_denier(denier: Denier) -> Json:
    match denier:
        case Guard(hook=hook):
            return {"type": "guard", "hook": hook}
        case Reviewer(verdict=verdict):
            match verdict:
                case Denied(rule=rule):
                    return {"type": "reviewer", "verdict": "denied", "rule": rule}
                case NoVerdict():
                    return {"type": "reviewer", "verdict": "no_verdict"}
                case Unavailable():
                    return {"type": "reviewer", "verdict": "unavailable"}


def emit_context_size(context: ContextSize | None) -> Json:
    match context:
        case None:
            return None
        case ContextSize(tokens=tokens, previous=previous):
            return {"tokens": tokens, "previous": previous}


def parse_verdict(text: str) -> Verdict:
    """What a beforeTool hook printed. Empty allows."""
    if not text.strip():
        return Allow()
    fields = result_fields(text)
    context = optional_str(fields, "context")
    match fields.get("decision", "allow"):
        case "deny":
            return parse_deny(fields, context)
        case "allow":
            return parse_allow(fields, context)
        case decision:
            raise ValueError(f"unknown decision {decision!r}")


def parse_note(text: str) -> Note:
    """What a hook printed at an event it only observes. A field only a
    verdict has, such as a deny after the tool ran, is an error rather than
    dropped."""
    if not text.strip():
        return Note()
    fields = result_fields(text)
    match sorted(fields.keys() - NOTE_FIELDS):
        case []:
            return Note(optional_str(fields, "context"))
        case verdict_fields:
            raise ValueError(f"only beforeTool may set {verdict_fields}")


def parse_deny(fields: JsonObject, context: str | None) -> Deny:
    match fields.get("updatedInput"):
        case None:
            return Deny(parse_reason(fields), context)
        case _:
            raise ValueError("a deny rewrites no input")


def parse_allow(fields: JsonObject, context: str | None) -> Allow:
    if "reason" in fields:
        raise ValueError("only a deny has a reason")
    match fields.get("updatedInput"):
        case None:
            return Allow(context)
        case dict() as updated:
            return Allow(context, updated)
        case _:
            raise ValueError("updatedInput is not an object")


def result_fields(text: str) -> JsonObject:
    match parse_json(text):
        case dict() as fields if fields.keys() <= RESULT_FIELDS:
            return fields
        case dict() as fields:
            raise ValueError(
                f"unknown field(s) {sorted(fields.keys() - RESULT_FIELDS)}"
            )
        case _:
            raise ValueError("the result is not a JSON object")


def parse_reason(fields: JsonObject) -> str:
    match fields.get("reason"):
        case str(reason) if reason.strip():
            return reason
        case _:
            raise ValueError("a deny needs a reason")


def emit_result(result: Result) -> str:
    match result:
        case Allow(context=context, updated_input=updated):
            fields: JsonObject = {"decision": "allow"}
            if updated is not None:
                fields["updatedInput"] = updated
        case Deny(reason=reason, context=context):
            fields = {"decision": "deny", "reason": reason}
        case Note(context=context):
            fields = {}
    if context is not None:
        fields["context"] = context
    return json.dumps(fields)


def optional_str(fields: JsonObject, key: str) -> str | None:
    match fields.get(key):
        case None | "":
            return None
        case str(value):
            return value
        case _:
            raise ValueError(f"{key} is not a string")


def as_list(value: Json) -> list[Json]:
    match value:
        case list():
            return value
        case _:
            raise ValueError(f"not a list: {value!r}")


def as_str(value: Json) -> str:
    match value:
        case str():
            return value
        case _:
            raise ValueError(f"not a string: {value!r}")


def parse_json(text: str) -> Json:
    return cast("Json", json.loads(text))


# The tool-call timing log: one JSON line per ended tool call, beside the hook
# wire rather than on it. A backend builds the record and appends its line; no
# hook sees it.


@dataclass(frozen=True, slots=True)
class ExitCode:
    """The shell command exited with status `code`."""

    code: int


@dataclass(frozen=True, slots=True)
class Interrupted:
    """The person interrupted the call."""


@dataclass(frozen=True, slots=True)
class Other:
    """Any other failure. Its text is never logged: it may hold anything."""


type ErrorClass = ExitCode | Interrupted | Other


@dataclass(frozen=True, slots=True)
class Succeeded:
    """The tool ran and reported no failure."""


@dataclass(frozen=True, slots=True)
class Failed:
    error: ErrorClass


type ToolOutcome = Succeeded | Failed


@dataclass(frozen=True, slots=True)
class Shell:
    """A shell call: its whole command, and whether it ran in the background."""

    cmd: str
    background: bool


@dataclass(frozen=True, slots=True)
class OtherTool:
    """Any tool but the shell."""


type ToolShape = Shell | OtherTool


def tool_shape(tool: Tool, tool_input: JsonObject) -> ToolShape:
    """A shell call's command and background flag; a command that is no
    string makes it a tool like any other."""
    match tool, tool_input:
        case Tool.SHELL, {"command": str(cmd)}:
            return Shell(cmd, tool_input.get("run_in_background") is True)
        case _:
            return OtherTool()


@dataclass(frozen=True, slots=True)
class ToolCallEnded:
    """A tool call ended at `end`, `duration_ms` after it started, None when
    the harness does not tell. `tool` is the harness's own name of the tool,
    not the vocabulary's, so two tools the vocabulary folds stay apart.

    Its line names each field as OpenTelemetry's semantic conventions do
    (https://github.com/open-telemetry/semantic-conventions, GenAI spans):

        end          the span's end time, RFC 3339 UTC
        duration_ms  the span's duration, in milliseconds
        call         gen_ai.tool.call.id
        tool         gen_ai.tool.name
        session      gen_ai.conversation.id
        role         gen_ai.agent.name
        cwd          process.working_directory
        cmd          process.command_line, cut to CMD_LIMIT characters
        error        error.type; `Exit code N` carries process.exit.code
        background   none: see `tool_call_line`
    """

    end: datetime
    duration_ms: int | None
    call: CallId | None
    tool: ToolName
    session: SessionId
    caller: Caller
    cwd: Path
    shape: ToolShape
    outcome: ToolOutcome


CMD_LIMIT = 200
OTHER_ERROR = "_OTHER"  # OpenTelemetry's `error.type` fallback


def tool_call_line(call: ToolCallEnded) -> bytes:
    """The call's log line: one JSON object, ASCII, `\\n`-terminated."""
    match call.shape:
        case Shell(cmd=full, background=background):
            cmd: str | None = full[:CMD_LIMIT]
        case OtherTool():
            cmd, background = None, False
    fields: JsonObject = {
        "end": emit_time(call.end),
        "duration_ms": call.duration_ms,
        "call": call.call,
        "tool": call.tool,
        "session": call.session,
        "role": caller_role(call.caller),
        "cwd": str(call.cwd),
        "cmd": cmd,
        "error": emit_outcome(call.outcome),
        # No OpenTelemetry name: a background call's duration may be its
        # launch only, so a reader must be able to leave it out.
        "background": background,
    }
    # ASCII, so a lone surrogate in a path or command is escaped, never an
    # encode error; no NaN, which RFC 8259 JSON has no word for.
    text = json.dumps(fields, ensure_ascii=True, allow_nan=False)
    return (text + "\n").encode("ascii")


def caller_role(caller: Caller) -> Role | None:
    """A subagent's type, else the lead's role, as `emit_caller` names them."""
    match caller:
        case Root(role=role):
            return role
        case Spawned(agent=Agent(role=role)):
            return role


def may_edit(role: Role | None, edit_roles: frozenset[str]) -> bool:
    """Whether a caller of `role` may edit, `edit_roles` the roles whose
    capabilities hold `edit`. With no role it may: an edit rule stays on where
    the hook cannot tell."""
    return role is None or role in edit_roles


def emit_outcome(outcome: ToolOutcome) -> str | None:
    match outcome:
        case Succeeded():
            return None
        case Failed(error=error):
            return emit_error(error)


def emit_error(error: ErrorClass) -> str:
    match error:
        case ExitCode(code=code):
            return f"Exit code {code}"
        case Interrupted():
            return "interrupted"
        case Other():
            return OTHER_ERROR


def state_home(env: Mapping[str, str]) -> Path | None:
    """XDG's state home: an absolute XDG_STATE_HOME, else HOME/.local/state.
    None: neither is absolute. analyze.py holds a copy; a test pins them."""
    match absolute(env.get("XDG_STATE_HOME")), absolute(env.get("HOME")):
        case Path() as state, _:
            return state
        case None, Path() as home:
            return home / ".local" / "state"
        case None, None:
            return None


def absolute(value: str | None) -> Path | None:
    """`value` as a path, None when unset, empty or relative, as XDG reads it."""
    return Path(value) if value and Path(value).is_absolute() else None


def append_tool_call(line: bytes, end: datetime, home: Path) -> None:
    """Appends `line` to the day file of `end` (its UTC date) under the state
    home `home`. Raises OSError on any failure, a short write too: a line
    glued to the next would lose both."""
    day = private_folder(home, "tool-calls") / f"{end.astimezone(UTC):%Y-%m-%d}.jsonl"
    fd = os.open(day, os.O_WRONLY | os.O_APPEND | os.O_CREAT, 0o600)
    try:
        written = os.write(fd, line)
    finally:
        os.close(fd)
    if written != len(line):
        raise OSError(f"wrote {written} of {len(line)} bytes to {day}")


def private_folder(home: Path, name: str) -> Path:
    """The harness's own folder `name` under the state home `home`, there and
    readable by its owner alone."""
    folder = home / "agents" / name
    folder.mkdir(mode=0o700, parents=True, exist_ok=True)
    # XDG leaves an existing directory's mode alone, and mkdir's mode yields
    # to the umask; this leaf is ours, so it is made private every time.
    folder.chmod(0o700)
    return folder
