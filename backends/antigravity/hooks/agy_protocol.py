"""agy 1.6.5's hook payloads as the neutral events of `agent_hook`, and the
hooks' verdicts and notes as agy's answers. Pure: agy_hook.py reads, dispatches
and prints.

    parse_tools(text) -> ToolNames          codegen/tools.nix' table as JSON
    parse_payload(text) -> Payload          ValueError on anything else
    caller(role, payload, prompt=None) -> Caller

A payload's events. `role` is the hook line's, "lead" for the lead; `requests`
are the transcript's:

    started(role, SessionStarted, prompt) -> SessionStart | AgentStart
    resumed(role, Invoking) -> SessionStart
    rerun(role, Invoking, prompt) -> AgentStart | None
    expansion(role, Prompted, skills) -> PromptExpansion | None
    before_tool(role, Calling, tools, skills_dir, read_lines) -> BeforeTool
    kill_target(Called, tools) -> KillNamed | KillAll | None
    after_tool(role, Called, tools, skills_dir, read_lines, context, victims)
        -> tuple[AfterTool, ...]
    handback(role, Stopped, report, response_model) -> BeforeTool
    agent_stop(role, Stopped, running, final_message, response_model, requests)
        -> AgentStop
    agent_error(role, Stopped, detail) -> AgentError

The Stop decision. `last_text` is "" when there is none. An Ended goes to
`agent_stop`. On a HandBack, dispatch `handback` and hand its verdict to
`retry`: a Continue is the answer, None goes on to `agent_stop`:

    stop_decision(Stopped, last_text) -> StopDecision
    retry(Verdict, continuing) -> Continue | None

A transcript's model name, and a payload's, which `parse_payload` splits:

    split_model(name) -> (ModelId, Effort | None) | None    None for "auto", ""

The limits are ../budget's: `read_lines` its `read.lines`, `step_bytes` its
`injectedStepBytes`, `answer_bytes` its `answerBytes`.

Answers, printed by `encoded` alone. `step_bytes` is at least 4, the longest
UTF-8 character, and `answer_bytes` holds a step of that size with each byte
escaped:

    verdict_answer(Verdict, step_bytes) -> JsonObject    never its Allow.context
    stop_answer(StopDecision, step_bytes) -> JsonObject
    flush(notes, step_bytes, answer_bytes) -> Flushed(answer, left)
    encoded(answer) -> str
"""

import json
import os.path
import re
from collections.abc import Collection, Iterator, Mapping, Sequence
from dataclasses import dataclass
from pathlib import Path
from typing import NewType
from uuid import UUID

from agent_hook import (
    AfterTool,
    Agent,
    AgentError,
    AgentId,
    AgentStart,
    AgentStop,
    Allow,
    BeforeTool,
    Caller,
    CallId,
    ContextSize,
    Deny,
    Effort,
    ErrorKind,
    Harness,
    Json,
    JsonObject,
    Model,
    ModelId,
    PromptExpansion,
    ProviderName,
    Request,
    Role,
    Root,
    SessionId,
    SessionStart,
    SkillName,
    Source,
    Spawned,
    Tool,
    ToolName,
    Verdict,
    as_list,
    as_str,
    parse_json,
)

# A canonical UUID, so it is safe as a file name.
ConversationId = NewType("ConversationId", str)

type ToolNames = Mapping[str, Tool]

HARNESS = Harness("antigravity")
# OpenTelemetry's gen_ai.provider.name for Gemini on any Google endpoint.
PROVIDER = ProviderName("gcp.gen_ai")
LEAD = Role("lead")

# The events agy has and no neutral event matches: never registered.
UNSUPPORTED = frozenset({"PostInvocation"})

# What agy joins to a model's id, as in `gemini-4-neon-high`.
EFFORTS = frozenset({"low", "medium", "high", "xhigh", "max"})

BLANK_REASON = (
    "Your last message was blank. Write your answer or your report as plain text."
)

SKILL_COMMAND = re.compile(r"/(\S+)(?:\s+(.*))?", re.DOTALL)
CHILD_ID = re.compile(r"[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12}")

# The neutral keys only we may fill: agy has no such argument, or none whose value
# means the same. An agent's own is dropped, also when there is nothing to fill in.
OURS: Mapping[Tool, frozenset[str]] = {
    Tool.DELEGATE: frozenset({"model"}),
    Tool.READ: frozenset({"limit", "offset"}),
}

# agy's error text names a google.rpc.Code.
ERROR_STATUS = re.compile(r"\bStatus: ([A-Z_]+)")
ERROR_KINDS: Mapping[str, ErrorKind] = {
    "RESOURCE_EXHAUSTED": ErrorKind.RATE_LIMITED,
    "UNAUTHENTICATED": ErrorKind.AUTH_FAILED,
    "PERMISSION_DENIED": ErrorKind.AUTH_FAILED,
    "INVALID_ARGUMENT": ErrorKind.INVALID_REQUEST,
    "FAILED_PRECONDITION": ErrorKind.INVALID_REQUEST,
    "NOT_FOUND": ErrorKind.INVALID_REQUEST,
    "INTERNAL": ErrorKind.SERVER_ERROR,
    "UNAVAILABLE": ErrorKind.SERVER_ERROR,
    "DEADLINE_EXCEEDED": ErrorKind.SERVER_ERROR,
}

# agy's argument names -> the neutral input's, which the kernel and the guards
# read.
NEUTRAL_KEYS: Mapping[Tool, Mapping[str, str]] = {
    Tool.SHELL: {"CommandLine": "command"},
    Tool.READ: {"Path": "file_path"},
    Tool.EDIT: {"Path": "file_path"},
    Tool.WRITE: {"Path": "file_path"},
    Tool.DELEGATE: {"TypeName": "subagent_type", "Prompt": "prompt"},
    Tool.CONTINUE_AGENT: {"Recipient": "to", "Message": "message"},
}


@dataclass(frozen=True, slots=True)
class Conversation:
    """What every native payload tells: `own` is `root` in the lead's."""

    own: ConversationId
    root: ConversationId
    cwd: Path
    transcript: Path | None
    # None while agy picks it, which it does not tell.
    model: ModelId | None

    @property
    def is_root(self) -> bool:
        return self.own == self.root


@dataclass(frozen=True, slots=True)
class ToolCall:
    id: CallId
    name: ToolName
    args: JsonObject


@dataclass(frozen=True, slots=True)
class Returned:
    result: str


@dataclass(frozen=True, slots=True)
class Errored:
    """The tool failed. A shell's non-zero exit is no failure to agy."""


type Outcome = Returned | Errored


@dataclass(frozen=True, slots=True)
class Answered:
    """The model's last answer called no tool."""


@dataclass(frozen=True, slots=True)
class ModelFailed:
    detail: str


@dataclass(frozen=True, slots=True)
class CutShort:
    """Any other end: a limit, a hook, the person."""


type Ending = Answered | ModelFailed | CutShort


@dataclass(frozen=True, slots=True)
class SessionStarted:
    conversation: Conversation


@dataclass(frozen=True, slots=True)
class Prompted:
    """The person's prompt, which only the lead gets."""

    session: ConversationId
    cwd: Path
    prompt: str


@dataclass(frozen=True, slots=True)
class Invoking:
    """A model request is next: the run's `invocation`th from 0, after `steps`
    steps of the conversation."""

    conversation: Conversation
    invocation: int
    steps: int


@dataclass(frozen=True, slots=True)
class Calling:
    conversation: Conversation
    call: ToolCall


@dataclass(frozen=True, slots=True)
class Called:
    conversation: Conversation
    call: ToolCall
    outcome: Outcome


@dataclass(frozen=True, slots=True)
class Stopped:
    """`idle`: nothing it started still runs. `continuing`: a Stop hook's
    `continue` made this run go on."""

    conversation: Conversation
    ending: Ending
    idle: bool
    continuing: bool


type Native = SessionStarted | Invoking | Calling | Called | Stopped
type Payload = Native | Prompted


@dataclass(frozen=True, slots=True)
class KillNamed:
    """These and all they started."""

    ids: tuple[ConversationId, ...]


@dataclass(frozen=True, slots=True)
class KillAll:
    """All the caller started."""


@dataclass(frozen=True, slots=True)
class StillRunning:
    """agy wakes it later: no event yet."""


@dataclass(frozen=True, slots=True)
class Ended:
    """It ended and owes no report: the lead, or a run that was cut short.
    `final_message` is None when it left none. A run that was cut short leaves
    none: its last text is half done, or an older run's."""

    final_message: str | None


@dataclass(frozen=True, slots=True)
class Failed:
    """Its last text is an older answer's, so there is no hand-back."""

    detail: str


@dataclass(frozen=True, slots=True)
class HandBack:
    """A child's last answer is its report."""

    report: str


@dataclass(frozen=True, slots=True)
class Continue:
    reason: str


type StopDecision = StillRunning | Ended | Failed | HandBack | Continue


@dataclass(frozen=True, slots=True)
class Flushed:
    """`left` are the notes that found no room, in order: the last ones of
    those given, the first of them maybe only its unsent tail."""

    answer: JsonObject
    left: tuple[str, ...]


# ---- Payloads ----------------------------------------------------------------


def parse_tools(text: str) -> ToolNames:
    """Inverts the table: each agy tool belongs to one vendor-free name."""
    match parse_json(text):
        case dict() as table:
            return {
                as_str(tool): Tool(name)
                for name, tools in table.items()
                for tool in as_list(tools)
            }
        case _:
            raise ValueError("the tool table is not a JSON object")


def parse_payload(text: str) -> Payload:
    try:
        payload = parse_json(text)
    except RecursionError as error:
        raise ValueError("the payload is nested too deep") from error
    match payload:
        case {"hookEventName": str(event)} if event in UNSUPPORTED:
            raise ValueError(f"unsupported event {event}")
        case {"hookEventName": "SessionStart"}:
            return SessionStarted(parse_conversation(payload))
        # Python takes a bool for an int.
        case {"invocationNum": bool()} | {"initialNumSteps": bool()}:
            raise ValueError("a count of the payload is a boolean")
        case {
            "hookEventName": "PreInvocation",
            "invocationNum": int(invocation),
            "initialNumSteps": int(steps),
        }:
            return Invoking(parse_conversation(payload), invocation, steps)
        case {"hookEventName": "PreToolUse", "toolCall": call}:
            return Calling(parse_conversation(payload), parse_call(call))
        case {
            "hookEventName": "PostToolUse",
            "toolCall": call,
            "result": str(result),
            "error": str(error),
        }:
            outcome = Errored() if error else Returned(result)
            return Called(parse_conversation(payload), parse_call(call), outcome)
        case {
            "hookEventName": "Stop",
            "terminationReason": str(reason),
            "error": str(error),
            "fullyIdle": bool(idle),
            "continuationActive": bool(continuing),
        }:
            return Stopped(
                parse_conversation(payload),
                parse_ending(reason, error),
                idle,
                continuing,
            )
        case {
            "hook_event_name": "UserPromptSubmit",
            "session_id": str(session),
            "cwd": str(cwd),
            "prompt": str(prompt),
        }:
            return Prompted(conversation_id(session), working_dir(cwd), prompt)
        case _:
            raise ValueError("not an agy hook payload with its fields")


def parse_conversation(payload: JsonObject) -> Conversation:
    match payload:
        case {
            "conversationId": str(own),
            "rootConversationId": str(root),
            "cwd": str(cwd),
            "transcriptPath": str(transcript),
            "modelName": str(model),
        }:
            return Conversation(
                conversation_id(own),
                conversation_id(root),
                working_dir(cwd),
                normalised(transcript),
                model_id(model),
            )
        case _:
            raise ValueError("the payload lacks a field every event has")


def model_id(name: str) -> ModelId | None:
    match split_model(name):
        case None:
            return None
        case model, _:
            return model


def conversation_id(text: str) -> ConversationId:
    if str(UUID(text)) != text:
        raise ValueError(f"not a canonical UUID: {text!r}")
    return ConversationId(text)


def parse_call(call: Json) -> ToolCall:
    match call:
        case {"id": str(call_id), "name": str(name), "args": dict() as args}:
            return ToolCall(CallId(call_id), ToolName(name), args)
        case _:
            raise ValueError("toolCall lacks its id, name or args")


def parse_ending(reason: str, error: str) -> Ending:
    match reason:
        case "NO_TOOL_CALL":
            return Answered()
        case "ERROR":
            return ModelFailed(error)
        case _:
            return CutShort()


def working_dir(path: str) -> Path:
    match normalised(path):
        case None:
            raise ValueError(f"cwd {path!r} is not absolute")
        case cwd:
            return cwd


def normalised(path: str) -> Path | None:
    """As `agent_hook` takes a path, None for a relative one. normpath alone
    keeps a leading `//`."""
    if not path.startswith("/"):
        return None
    return Path("/" + os.path.normpath(path).lstrip("/"))


def caller(role: Role, payload: Payload, prompt: str | None = None) -> Caller:
    """`prompt` is what a child was started with, None when unknown."""
    match payload:
        case Prompted():
            return root_caller(role)
        case (
            SessionStarted(conversation)
            | Invoking(conversation)
            | Calling(conversation)
            | Called(conversation)
            | Stopped(conversation)
        ):
            if conversation.is_root:
                return root_caller(role)
            return Spawned(Agent(AgentId(conversation.own), role, prompt))


def root_caller(role: Role) -> Root:
    return Root(None if role == LEAD else role)


# ---- Events ------------------------------------------------------------------


def started(
    role: Role, payload: SessionStarted, prompt: str | None
) -> SessionStart | AgentStart:
    match caller(role, payload, prompt):
        case Root():
            return session_start(role, payload, Source.STARTUP)
        case Spawned(agent):
            return agent_start(payload.conversation, agent)


def resumed(role: Role, payload: Invoking) -> SessionStart:
    """agy tells no resume: the shell knows it by a new launch id."""
    return session_start(role, payload, Source.RESUME)


def rerun(role: Role, payload: Invoking, prompt: str | None) -> AgentStart | None:
    """A child that ended and runs again, woken by a message: agy sends no
    SessionStart for it. Its first run has no steps yet."""
    match caller(role, payload, prompt):
        case Spawned(agent) if payload.invocation == 0 and payload.steps > 0:
            return agent_start(payload.conversation, agent)
        case Root() | Spawned():
            return None


def session_start(
    role: Role, payload: SessionStarted | Invoking, source: Source
) -> SessionStart:
    conversation = payload.conversation
    model = conversation.model
    return SessionStart(
        SessionId(conversation.root),
        conversation.cwd,
        caller(role, payload),
        source,
        HARNESS,
        conversation.transcript,
        None if model is None else Model(model, PROVIDER),
    )


def agent_start(conversation: Conversation, agent: Agent) -> AgentStart:
    return AgentStart(
        SessionId(conversation.root),
        conversation.cwd,
        agent,
        harness=HARNESS,
        transcript=conversation.transcript,
    )


def expansion(
    role: Role, payload: Prompted, skills: Collection[str]
) -> PromptExpansion | None:
    match SKILL_COMMAND.fullmatch(payload.prompt):
        case re.Match() as typed if typed[1] in skills:
            return PromptExpansion(
                SessionId(payload.session),
                payload.cwd,
                caller(role, payload),
                SkillName(typed[1]),
                typed[2] or "",
                harness=HARNESS,
            )
        case _:
            return None


def before_tool(
    role: Role, payload: Calling, tools: ToolNames, skills_dir: Path, read_lines: int
) -> BeforeTool:
    conversation, asker = payload.conversation, caller(role, payload)
    tool, tool_input = neutral_call(payload, asker, tools, skills_dir, read_lines)
    names_model = tool is Tool.DELEGATE and "model" in tool_input
    return BeforeTool(
        SessionId(conversation.root),
        conversation.cwd,
        asker,
        tool,
        tool_input,
        harness=HARNESS,
        transcript=conversation.transcript,
        call=payload.call.id,
        provider=PROVIDER if names_model else None,
    )


def kill_target(payload: Called, tools: ToolNames) -> KillNamed | KillAll | None:
    """Whom a kill that worked named; None for any other call. agy answers with
    roles, not ids, so the shell finds the victims."""
    match neutral_tool(payload.call, tools), payload.outcome:
        case Tool.STOP_AGENT, Returned():
            return killed(payload.call.args)
        case Tool.STOP_AGENT, Errored():
            return None
        case (
            (
                Tool.SHELL
                | Tool.READ
                | Tool.EDIT
                | Tool.WRITE
                | Tool.HANDBACK
                | Tool.WEB
                | Tool.DELEGATE
                | Tool.SKILL
                | Tool.CONTINUE_AGENT
                | Tool.OTHER
            ),
            Returned() | Errored(),
        ):
            return None


def killed(args: JsonObject) -> KillNamed | KillAll:
    match args.get("Action"):
        case "kill":
            ids = as_list(args.get("ConversationIds"))
            return KillNamed(tuple(conversation_id(as_str(each)) for each in ids))
        case _:
            return KillAll()


def after_tool(  # noqa: PLR0913 - each a fact the payload does not hold
    role: Role,
    payload: Called,
    tools: ToolNames,
    skills_dir: Path,
    read_lines: int,
    context: ContextSize | None,
    victims: Sequence[ConversationId],
) -> tuple[AfterTool, ...]:
    """The call's event; a kill's one per victim, with `context` on the first
    only, or its warning would come once per victim. A failed call has no
    output. A kill that stopped no agent is a plain call, so `context` is told."""
    conversation, asker = payload.conversation, caller(role, payload)
    tool, tool_input = neutral_call(payload, asker, tools, skills_dir, read_lines)

    def ran(
        tool: Tool, tool_input: JsonObject, output: Json, size: ContextSize | None
    ) -> AfterTool:
        return AfterTool(
            SessionId(conversation.root),
            conversation.cwd,
            asker,
            tool,
            tool_input,
            output,
            size,
            harness=HARNESS,
            transcript=conversation.transcript,
            call=payload.call.id,
        )

    match payload.outcome:
        case Errored():
            output = None
        case Returned(result):
            output = tool_output(tool, result)

    match tool, payload.outcome:
        case Tool.STOP_AGENT, Returned() if victims:
            return tuple(
                ran(
                    tool,
                    tool_input | {"task_id": victim},
                    output,
                    context if index == 0 else None,
                )
                for index, victim in enumerate(victims)
            )
        case Tool.STOP_AGENT, Returned() | Errored():
            return (ran(Tool.OTHER, tool_input, output, context),)
        case (
            (
                Tool.SHELL
                | Tool.READ
                | Tool.EDIT
                | Tool.WRITE
                | Tool.HANDBACK
                | Tool.WEB
                | Tool.DELEGATE
                | Tool.SKILL
                | Tool.CONTINUE_AGENT
                | Tool.OTHER
            ),
            Returned() | Errored(),
        ):
            return (ran(tool, tool_input, output, context),)


def tool_output(tool: Tool, result: str) -> Json:
    """A shell's and a spawn's as the kernel reads them, any other's as agy
    gave it."""
    match tool:
        case Tool.SHELL:
            return {"stdout": result.replace("\r\n", "\n")}
        case Tool.DELEGATE:
            match CHILD_ID.search(result):
                case None:
                    raise ValueError("a spawn's result names no child")
                case child:
                    return {"agentId": child[0]}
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
            return result


def neutral_call(
    payload: Calling | Called,
    asker: Caller,
    tools: ToolNames,
    skills_dir: Path,
    read_lines: int,
) -> tuple[Tool, JsonObject]:
    call = payload.call
    tool = neutral_tool(call, tools)
    names = NEUTRAL_KEYS.get(tool, {})
    added = added_input(tool, call.args, asker, payload.conversation.model, read_lines)
    # An agent's own argument under a neutral name must not hide the real one.
    reserved = {*names.values(), *added, *OURS.get(tool, ())}
    kept = {k: v for k, v in call.args.items() if k not in reserved}
    named = {names.get(key, key): value for key, value in kept.items()} | added
    is_read = tool is Tool.READ
    match skill_read(call.args.get("Path"), skills_dir) if is_read else None:
        case None:
            return tool, named
        case skill:
            return Tool.SKILL, {"skill": skill}


def neutral_tool(call: ToolCall, tools: ToolNames) -> Tool:
    """agy's one tool for subagents lists them too: only a kill stops one."""
    match tools.get(call.name, Tool.OTHER), call.args.get("Action"):
        case Tool.STOP_AGENT, "kill" | "kill_all":
            return Tool.STOP_AGENT
        case Tool.STOP_AGENT, _:
            return Tool.OTHER
        case tool, _:
            return tool


def added_input(
    tool: Tool,
    args: JsonObject,
    asker: Caller,
    running: ModelId | None,
    read_lines: int,
) -> JsonObject:
    """`running` is the asker's own model."""
    match tool:
        case Tool.SHELL:
            # agy moves a long command to the background by itself and has no
            # such argument, so wait-guard must not ask for it.
            return {"run_in_background": True}
        case Tool.DELEGATE:
            # As on the other two: a child waits for its own children.
            return {"run_in_background": isinstance(asker, Root)} | spawn_model(
                args, running
            )
        case Tool.READ:
            return read_limit(args, read_lines)
        case (
            Tool.EDIT
            | Tool.WRITE
            | Tool.HANDBACK
            | Tool.WEB
            | Tool.SKILL
            | Tool.STOP_AGENT
            | Tool.CONTINUE_AGENT
            | Tool.OTHER
        ):
            return {}


def spawn_model(args: JsonObject, running: ModelId | None) -> JsonObject:
    """A child runs on its starter's model. `Model` can name a tier instead,
    such as `flash`, and agy does not tell which model that is."""
    match args.get("Model", "inherit"), running:
        case "inherit", str(model):
            return {"model": model}
        case _:
            return {}


def split_model(name: str) -> tuple[ModelId, Effort | None] | None:
    """None for `auto`: agy picks the model and does not tell which. None too
    for no name at all."""
    if name in {"auto", ""}:
        return None
    match name.rpartition("-"):
        case (model, _, effort) if model and effort in EFFORTS:
            return ModelId(model), Effort(effort)
        case _:
            return ModelId(name), None


def read_limit(args: JsonObject, read_lines: int) -> JsonObject:
    """The most lines a ranged read shows; none for a whole file, which
    read-guard judges by its size."""
    match args.get("StartLine"), args.get("EndLine"), args.get("ByteOffset"):
        case None, None, None:
            return {}
        case int(start), int(end), _:
            return {"limit": end - start + 1}
        case None, int(end), _:
            return {"limit": end}
        case _:
            return {"limit": read_lines}


def skill_read(path: Json, skills_dir: Path) -> str | None:
    """The skill whose SKILL.md `path` is. A path with `..` is none: a link in
    it could lead elsewhere, and the guards see no path in a skill's call."""
    match path:
        case str() if ".." not in Path(path).parts:
            file = Path(path)
            ours = file.name == "SKILL.md" and file.parent.parent == skills_dir
            return file.parent.name if ours else None
        case _:
            return None


def handback(
    role: Role, payload: Stopped, report: str, response_model: ModelId | None
) -> BeforeTool:
    """agy has no hand-back tool: a child's last text is its report."""
    conversation = payload.conversation
    return BeforeTool(
        SessionId(conversation.root),
        conversation.cwd,
        caller(role, payload),
        Tool.HANDBACK,
        {"message": report},
        harness=HARNESS,
        transcript=conversation.transcript,
        response_model=response_model,
    )


def agent_stop(  # noqa: PLR0913 - each a fact the payload does not hold
    role: Role,
    payload: Stopped,
    running: Sequence[ConversationId],
    final_message: str | None,
    response_model: ModelId | None,
    requests: Sequence[Request],
) -> AgentStop:
    conversation = payload.conversation
    return AgentStop(
        SessionId(conversation.root),
        conversation.cwd,
        caller(role, payload),
        tuple(AgentId(each) for each in running),
        harness=HARNESS,
        transcript=conversation.transcript,
        response_model=response_model,
        final_message=final_message,
        requests=tuple(requests),
    )


def agent_error(role: Role, payload: Stopped, detail: str) -> AgentError:
    conversation = payload.conversation
    return AgentError(
        SessionId(conversation.root),
        conversation.cwd,
        caller(role, payload),
        error_kind(detail),
        detail,
        harness=HARNESS,
        transcript=conversation.transcript,
    )


def error_kind(detail: str) -> ErrorKind:
    match ERROR_STATUS.search(detail):
        case None:
            return ErrorKind.UNKNOWN
        case status:
            return ERROR_KINDS.get(status[1], ErrorKind.UNKNOWN)


# ---- Stop --------------------------------------------------------------------


def stop_decision(payload: Stopped, last_text: str) -> StopDecision:
    if not payload.idle:
        return StillRunning()
    match payload.ending:
        case ModelFailed(detail):
            return Failed(detail)
        case CutShort():
            return Ended(None)
        case Answered() if not last_text.strip() and not payload.continuing:
            return Continue(BLANK_REASON)
        case Answered() if payload.conversation.is_root:
            return Ended(last_text or None)
        case Answered():
            return HandBack(last_text)


def retry(verdict: Verdict, *, continuing: bool) -> Continue | None:
    """A refused hand-back gets one more try, never a second. `continuing` is
    the Stopped's."""
    match verdict:
        case Deny() if not continuing:
            return Continue(deny_text(verdict))
        case Deny() | Allow():
            return None


# ---- Answers -----------------------------------------------------------------


def verdict_answer(verdict: Verdict, step_bytes: int) -> JsonObject:
    match verdict:
        case Deny():
            return {
                "decision": "deny",
                "reason": head(deny_text(verdict), step_bytes),
            }
        case Allow(updated_input=None):
            return {"decision": "allow"}
        case Allow():
            # No hook of ours rewrites. Letting the unchanged call run would
            # drop the rewrite silently; this ends as a deny.
            raise ValueError("a hook rewrote the input, which agy's adapter cannot do")


def deny_text(deny: Deny) -> str:
    """All the model sees of the call, so it carries the context too."""
    match deny.context:
        case None:
            return deny.reason
        case context:
            return f"{deny.reason}\n\n{context}"


def stop_answer(decision: StopDecision, step_bytes: int) -> JsonObject:
    match decision:
        case Continue(reason):
            return {"decision": "continue", "reason": head(reason, step_bytes)}
        case StillRunning() | Ended() | Failed() | HandBack():
            return {}


def flush(notes: Sequence[str], step_bytes: int, answer_bytes: int) -> Flushed:
    """PreInvocation's answer: as many of the notes' steps, in order, as fit
    `answer_bytes`."""
    steps: list[Json] = []
    size = len(encoded({"injectSteps": []}))
    for index, note in enumerate(notes):
        sent = 0
        for text in split(note, step_bytes):
            step: JsonObject = {"systemMessage": {"systemMessage": text}}
            # Escapes grow a text, so only the encoded step tells its size.
            size += len(encoded(step)) + len(",")
            if size > answer_bytes:
                return Flushed(
                    {"injectSteps": steps}, (note[sent:], *notes[index + 1 :])
                )
            steps.append(step)
            sent += len(text)
    return Flushed({"injectSteps": steps} if steps else {}, ())


def split(text: str, step_bytes: int) -> Iterator[str]:
    while text:
        part = head(text, step_bytes)
        yield part
        text = text[len(part) :]


def head(text: str, limit: int) -> str:
    """The longest start of `text` within `limit` UTF-8 bytes."""
    return text.encode()[:limit].decode(errors="ignore")


def encoded(answer: JsonObject) -> str:
    """ASCII, so its length is its bytes in any locale."""
    return json.dumps(answer, separators=(",", ":"))
