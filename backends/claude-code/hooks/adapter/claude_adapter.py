"""agent-hook-claude: Claude Code's side of the neutral hook contract.

    agent-hook-claude <tools.json> <manifest.json>

Claude runs it for every event a profile's hooks use. It turns Claude's hook
JSON into a neutral event, runs that event's hooks through the frontend's
dispatcher (agent_hook.py), and prints the folded result as Claude's output.
`tools.json` is codegen/tools.nix, Claude's tools by their vendor-free name;
the manifest is the hooks, each event's in order. A tool with no vendor-free
name is `other`, which only hooks naming no tools see.

A shell call's `history` and a tool result's `context` come from the calling
agent's own transcript, its last TAIL_BYTES only. A subagent's hand-back and
its stop carry the `response_model` of its whole transcript, the last
`message.model` there but `<synthetic>`, and a session's end the context peak
of the lead's. Every stop, the lead's too, carries the `requests` of the
agent's whole transcript, each by its last line, as Claude counted them: the
kernel sums them, so no event carries a summed usage. A stop's `final_message`
is Claude's `last_assistant_message`, else the last text in that tail. The
lead's stop carries the watchdog's `waits` in its last turn, read back from
the end of its transcript to the turn's prompt. The lead's tool call, stop
and session end carry what the person said (`messages`), from its whole
transcript. Every subagent event names
the agent's `prompt`, the text of line 0 of its own transcript. A transcript
it cannot read gives none: they are facts a hook may use, never a reason to
fail the call.

A StopFailure is the neutral `agentError`, Claude's `error` mapped to a
neutral kind, and a SessionEnd `sessionEnded`: Claude ignores what either
prints.

A PreToolUse that hooks deny is one neutral `toolDenied` event per denying
hook, sent after its answer: a hook that fails there changes nothing Claude
sees. A PermissionDenied, a call auto mode's classifier blocked, is one too,
its verdict parsed from Claude's `reason` (reviewer_verdict). Claude gets
`{}` for it.

A PostToolUse and a PostToolUseFailure each end a tool call: after its answer
the adapter appends the call's timing line to the day's file under
$XDG_STATE_HOME/agents/tool-calls (agent_hook's `ToolCallEnded`). A
PostToolUseFailure has no neutral event: no hook runs and Claude gets `{}`. A
line it cannot write is lost silently, never a changed answer.

Every event names the session's launch dir, Claude's CLAUDE_PROJECT_DIR. Each
of the lead's names the role it was started as, its `agent_type` under
`--agent`, as its `Root` caller's role.

A session's start appends `export STATE_SESSION=<session id>` to the file
Claude names in CLAUDE_ENV_FILE, which Claude sources before each shell
command: so an agent's own `state` calls name their session. `exec </dev/null`
follows it, so no command waits on a stdin nobody writes to (shell_setup).

A subagent's start waits, before its hooks run, until 3 s after the first
start of its role in its session: Claude sends the agent's first request only
once this answers, so siblings read the prompt cache the first one writes
instead of each writing it again. The starts are in
$XDG_STATE_HOME/agents/agent-starts/starts.json, under a lock. A map or lock
it cannot use is lost silently: the agent starts, with its context.

Input it cannot read exits 1 with the error on stderr: Claude shows it and lets
the call go on. A hook's own failure is the dispatcher's, and becomes context.
"""

import fcntl
import json
import os
import re
import shlex
import sys
import time
from collections.abc import Callable, Iterable, Iterator, Mapping, Sequence
from contextlib import suppress
from dataclasses import dataclass, replace
from datetime import UTC, datetime
from pathlib import Path
from typing import NewType, TextIO, assert_never

from agent_hook import (
    AfterTool,
    Agent,
    AgentError,
    AgentId,
    AgentStart,
    AgentStop,
    Allow,
    BeforeTool,
    ByHook,
    Caller,
    CallId,
    ContextSize,
    Denial,
    Denied,
    Deny,
    Effort,
    EndReason,
    ErrorClass,
    ErrorKind,
    Event,
    ExitCode,
    Failed,
    Harness,
    HumanMessage,
    Interrupted,
    Json,
    JsonObject,
    Manifest,
    MessageId,
    Model,
    ModelId,
    Note,
    NoVerdict,
    Observed,
    Other,
    OtherTool,
    PromptExpansion,
    Request,
    RequestId,
    Reviewer,
    ReviewerVerdict,
    Role,
    Root,
    RuleName,
    SessionEnded,
    SessionId,
    SessionStart,
    Shell,
    SkillName,
    Source,
    Spawned,
    Succeeded,
    Tool,
    ToolCallEnded,
    ToolDenied,
    ToolName,
    ToolShape,
    Unavailable,
    Verdict,
    WatchdogWait,
    append_tool_call,
    as_list,
    as_str,
    denied_call,
    dispatch_note,
    dispatch_verdict,
    guard_denials,
    hooks_for,
    parse_json,
    parse_launch_dir,
    parse_manifest,
    parse_transcript,
    private_folder,
    record_denials,
    run_note_hook,
    run_verdict_hook,
    state_home,
    tool_call_line,
    tool_shape,
    watchdog_wait,
)

# Claude's tool name -> its vendor-free name.
type ToolNames = Mapping[str, Tool]

# A transcript's lines, read on demand: most events need none.
type ReadLines = Callable[[Path], Sequence[bytes]]
# A transcript's lines newest first, read as far as the caller takes them.
type ReadBackwards = Callable[[Path], Iterable[bytes]]


@dataclass(frozen=True, slots=True)
class Reads:
    """The ways the adapter reads a transcript: its tail, enough for the
    recent facts; the whole file, for the tokens of every request; back
    from its end, as far as the last turn goes; its first line alone, the
    prompt; or the lines that may hold a person's words."""

    tail: ReadLines
    whole: ReadLines
    backwards: ReadBackwards
    head: ReadLines
    human: ReadLines


# Enough for two model calls unless a single result is larger, which only
# costs `previous`; and for the shell commands a subagent ran lately.
TAIL_BYTES = 256 * 1024

HARNESS = Harness("claude-code")


def main() -> None:
    # The call's end as near as the adapter can tell: Claude sends no time.
    end = datetime.now(UTC)
    try:
        tools_path, manifest_path = sys.argv[1:]
        tools = parse_tools(Path(tools_path).read_text())
        manifest = parse_manifest(Path(manifest_path).read_text())
        payload = parse_json(sys.stdin.read())
        event = parse_hook(
            payload,
            tools,
            Reads(tail_lines, whole_lines, lines_backwards, head_lines, human_lines),
            os.environ.get("CLAUDE_PROJECT_DIR"),
        )
        ended = tool_call_ended(payload, tools, end)
    except ValueError as error:
        sys.exit(f"agent-hook-claude: {error}")
    match event, os.environ.get("CLAUDE_ENV_FILE"):
        case SessionStart(session=session), str(env_file):
            with Path(env_file).open("a") as file:
                _ = file.write(shell_setup(session))
        case _:
            pass
    # Before the hooks run: they queue on the run store.
    match event, state_home(os.environ):
        case AgentStart(session=session, agent=agent), Path() as home if agent.role:
            # A failed hold only costs a cache read: the agent still starts.
            with suppress(OSError):
                # `time.monotonic` is one clock for all processes, since Python
                # 3.5 (https://docs.python.org/3/library/time.html#time.monotonic),
                # and no wall-clock step stretches a wait.
                hold_sibling(home, session, agent.role, time.monotonic, time.sleep)
        case _:
            pass
    output, denials = answer(manifest, event)
    # Claude has its answer before a denial is recorded or the log is touched,
    # and neither one's failure changes anything it sees.
    print(json.dumps(output), flush=True)
    record_denials(manifest, lambda: denied_events(event, payload, denials))
    match ended, state_home(os.environ):
        case ToolCallEnded(), Path() as home:
            with suppress(OSError):
                append_tool_call(tool_call_line(ended), ended.end, home)
        case _:
            pass


@dataclass(frozen=True, slots=True)
class ToolFailed:
    """A PostToolUseFailure: a tool call that failed. The vocabulary has no
    event for it, so no hook runs and Claude gets `{}`; its timing line is
    all it makes."""


def parse_hook(
    payload: Json, tools: ToolNames, read: Reads, project_dir: str | None
) -> Event | ToolFailed:
    match payload:
        case {"hook_event_name": "PostToolUseFailure"}:
            return ToolFailed()
        case _:
            return launched_in(parse_claude(payload, tools, read), project_dir)


def tool_call_ended(
    payload: Json, tools: ToolNames, end: datetime
) -> ToolCallEnded | None:
    """The timing record of the call a PostToolUse or PostToolUseFailure
    ends, None at any other event. Its keys every event needs are read as
    strictly as `parse_claude` reads them; a timing field Claude leaves out or
    shapes otherwise is none (`duration_ms`, `run_in_background`) or an Other
    error, never a failed hook."""
    match payload:
        case {
            "hook_event_name": "PostToolUse" | "PostToolUseFailure" as name,
            "session_id": str(session),
            "cwd": str(cwd),
            "tool_name": str(tool),
            "tool_input": dict() as tool_input,
        }:
            shape = tool_shape(vendor_free(tools, tool), tool_input)
            return ToolCallEnded(
                end,
                duration(payload.get("duration_ms")),
                parse_call(payload.get("tool_use_id")),
                ToolName(tool),
                SessionId(session),
                parse_caller(payload),
                Path(cwd),
                shape,
                Succeeded()
                if name == "PostToolUse"
                else Failed(
                    classify_error(
                        shape, payload.get("error"), payload.get("is_interrupt")
                    )
                ),
            )
        case {"hook_event_name": "PostToolUseFailure"}:
            raise ValueError(
                "a PostToolUseFailure lacks a session_id, cwd, tool_name or tool_input"
            )
        case _:
            return None


def duration(duration_ms: Json) -> int | None:
    match duration_ms:
        case bool():  # JSON's true is no number, though Python's bool is an int
            return None
        case int(ms):
            return ms
        case _:
            return None


# A failed shell call's error text starts with this line. An exit status fits
# 32 bits, so ten digits bound it; `int` refuses a string of 4300 digits or
# more, and the classification must never raise. `[0-9]`, not `\d`, which
# takes any Unicode digit.
EXIT_CODE = re.compile(r"Exit code ([0-9]{1,10})")


def classify_error(shape: ToolShape, error: Json, is_interrupt: Json) -> ErrorClass:
    """A failed call's error, from Claude's raw `error` and `is_interrupt`,
    whatever their shape: an interrupt wins, then a shell call's exit code on
    the error's first line, else Other. Only a shell call has an exit code:
    another tool's error text may start with the same words."""
    match is_interrupt, shape:
        case True, _:
            return Interrupted()
        case _, Shell():
            match exit_code(error):
                case int(code):
                    return ExitCode(code)
                case None:
                    return Other()
        case _, OtherTool():
            return Other()


def exit_code(error: Json) -> int | None:
    match error:
        case str():
            first = error.splitlines()[:1]
            found = EXIT_CODE.fullmatch(first[0]) if first else None
            return None if found is None else int(found[1])
        case _:
            return None


def launched_in(event: Event, project_dir: str | None) -> Event:
    """The event with the directory its session was launched in: Claude's
    CLAUDE_PROJECT_DIR, which a hook's env carries and a `cd` leaves put.
    Unset or empty, it names none. Claude promises no normalised path, which
    the contract takes, so it is normalised here."""
    match project_dir:
        case None | "":
            return event
        case str():
            return replace(
                event, launch_dir=parse_launch_dir(os.path.normpath(project_dir))
            )


def shell_setup(session: SessionId) -> str:
    """What each shell Claude runs after it does first: name the session, and
    close stdin. Claude gives a command that holds a `<` anywhere an open
    socket nobody writes to, so an `rg` with no path, `cat` or `jq` waits for
    ever; any other command already gets /dev/null.

    Claude's PowerShell tool receives none of the file's variables once one
    line is not a plain assignment, as the `exec` is not. Never turn that tool
    on without moving the `exec`, or its calls lose STATE_SESSION."""
    return f"export STATE_SESSION={shlex.quote(session)}\nexec </dev/null\n"


# How long, in seconds, a role's later agents wait for its first one. A prompt
# cache entry can be read only once the first response has started
# (https://platform.claude.com/docs/en/build-with-claude/prompt-caching). In
# real transcripts siblings read it all from 1 s after the first; the rest is
# margin.
HOLD = 3.0
# Between two tries of the lock, in seconds.
LOCK_POLL = 0.01

# Whose start an entry of the map is: a role's in one session, so a role alone
# cannot name one and hold agents across sessions. `start_key` makes it.
StartKey = NewType("StartKey", str)


def hold_sibling(
    home: Path,
    session: SessionId,
    role: Role,
    now: Callable[[], float],
    sleep: Callable[[float], None],
) -> None:
    """Returns at once for the first agent of `role` in `session`, and HOLD
    seconds after that one's start for the others; never later than HOLD after
    the call, the wait for the lock included. `now` must be a clock all
    processes share. Raises OSError when the map cannot be used, a lock still
    taken after HOLD among them."""
    begin = now()

    def left() -> float:
        return HOLD - (now() - begin)

    # The state home, not XDG's runtime directory: a Mac has none, and
    # private_folder is there already. Nothing here needs to outlive a boot.
    starts = private_folder(home, "agent-starts") / "starts.json"
    with starts.open("a+", encoding="utf-8") as file:
        take_lock(file, left, sleep)
        # `now` once the lock is held: a sibling may have started meanwhile.
        mine = take_turn(file, start_key(session, role), now())
    # The close above wrote the map out, then unlocked it. An explicit LOCK_UN
    # would let the next process read it before the write.
    match mine:
        case Lead():
            pass
        case Wait(seconds=seconds):
            sleep(max(0.0, min(seconds, left())))


def start_key(session: SessionId, role: Role) -> StartKey:
    return StartKey(f"{session} {role}")


def take_lock(
    file: TextIO, left: Callable[[], float], sleep: Callable[[float], None]
) -> None:
    """Locks `file` until it is closed, or raises BlockingIOError once nothing
    is `left`: a stopped process may keep the lock for ever."""
    while True:
        try:
            return fcntl.flock(file, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            remaining = left()
            if remaining <= 0:
                raise
            sleep(min(LOCK_POLL, remaining))


@dataclass(frozen=True, slots=True)
class Lead:
    """No sibling started just before: go at once."""


@dataclass(frozen=True, slots=True)
class Wait:
    """A sibling did: go once `seconds` have passed."""

    seconds: float


def take_turn(file: TextIO, key: StartKey, now: float) -> Lead | Wait:
    """The turn of the agent `key` names, its start written down if it leads.
    `file` is the locked map, opened to append."""
    starts = read_starts(file)
    mine = turn(now, starts.get(key))
    match mine:
        case Lead():
            live = {
                other: started
                for other, started in starts.items()
                if turn(now, started) != Lead()
            }
            # In place: a rename would leave the lock on the old file.
            _ = file.truncate(0)
            _ = file.write(json.dumps(live | {key: now}))
        case Wait():
            pass
    return mine


def read_starts(file: TextIO) -> Mapping[StartKey, float]:
    """Each start in the map; none in one that cannot be parsed. `time.monotonic`
    writes only floats, so any other value is no start."""
    _ = file.seek(0)
    try:
        starts = as_object(parse_json(file.read()))
    except (ValueError, RecursionError):  # not UTF-8, not JSON, nested too deep
        return {}
    return {
        StartKey(key): start
        for key, start in starts.items()
        if isinstance(start, float)
    }


def turn(now: float, started: float | None) -> Lead | Wait:
    """What an agent does at `now` when its role's last leader went at
    `started`. A start in the future is no start: a reboot sets the clock back."""
    match started:
        case None:
            return Lead()
        case _:
            elapsed = now - started
            return Wait(HOLD - elapsed) if 0 <= elapsed < HOLD else Lead()


def answer(
    manifest: Manifest, event: Event | ToolFailed
) -> tuple[JsonObject, tuple[Denial, ...]]:
    """Claude's output, and each hook's deny it joins into one."""
    match event:
        case ToolFailed():
            return {}, ()
        case BeforeTool():
            verdict, denials = dispatch_verdict(
                hooks_for(manifest, event), event, run_verdict_hook
            )
            return verdict_to_claude(verdict), denials
        case (
            SessionStart()
            | AfterTool()
            | AgentStart()
            | PromptExpansion()
            | AgentStop()
            | AgentError()
            | SessionEnded()
        ):
            note = dispatch_note(hooks_for(manifest, event), event, run_note_hook)
            return note_to_claude(event, note), ()
        # Never `retry`, the one answer Claude takes here: the denial stands.
        case ToolDenied():
            return {}, ()


def denied_events(
    event: Event | ToolFailed, payload: Json, denials: Sequence[Denial]
) -> tuple[ToolDenied, ...]:
    """The toolDenied events of the call `payload` asks for, or says was
    blocked."""
    match event:
        case ToolDenied():
            return (event,)
        case BeforeTool():
            match payload:
                case {"tool_name": str(tool)}:
                    return guard_denials(event, ToolName(tool), denials)
                case _:
                    raise ValueError("a PreToolUse names no tool_name")
        case (
            ToolFailed()
            | SessionStart()
            | AfterTool()
            | AgentStart()
            | PromptExpansion()
            | AgentStop()
            | AgentError()
            | SessionEnded()
        ):
            return ()
        case _:
            assert_never(event)


def parse_tools(text: str) -> ToolNames:
    """Inverts the table: each Claude tool belongs to one vendor-free name."""
    match parse_json(text):
        case dict() as table:
            return {
                as_str(claude): Tool(name)
                for name, claudes in table.items()
                for claude in as_list(claudes)
            }
        case _:
            raise ValueError("the tool table is not a JSON object")


def parse_claude(  # noqa: C901, PLR0911, PLR0912 - one case per Claude event
    payload: Json, tools: ToolNames, read: Reads
) -> Event:
    match payload:
        case {"transcript_path": main}:
            session_transcript = parse_transcript(main)
        case _:
            session_transcript = None
    match payload:
        case {
            "hook_event_name": "SessionStart",
            "session_id": str(session),
            "cwd": str(cwd),
            "source": str(source),
        }:
            return SessionStart(
                SessionId(session),
                Path(cwd),
                calling(payload, read.head),
                Source(source),
                HARNESS,
                session_transcript,
                parse_model(payload.get("model")),
            )
        case {
            "hook_event_name": "PreToolUse",
            "session_id": str(session),
            "cwd": str(cwd),
            "tool_name": str(name),
            "tool_input": dict() as tool_input,
        }:
            caller = calling(payload, read.head)
            tool = vendor_free(tools, name)
            handed_back = (
                spanned(
                    transcript(payload.get("transcript_path"), caller, read.whole),
                    caller,
                )
                if tool == Tool.HANDBACK
                else []
            )
            return BeforeTool(
                SessionId(session),
                Path(cwd),
                caller,
                tool,
                tool_input,
                shell_history(
                    transcript(payload.get("transcript_path"), caller, read.tail),
                    tools,
                    skip=payload.get("tool_use_id"),
                )
                if tool == Tool.SHELL
                else (),
                harness=HARNESS,
                transcript=session_transcript,
                call=parse_call(payload.get("tool_use_id")),
                response_model=answering_model(handed_back),
                messages=said(payload.get("transcript_path"), caller, read.human),
            )
        case {
            "hook_event_name": "PostToolUse",
            "session_id": str(session),
            "cwd": str(cwd),
            "tool_name": str(name),
            "tool_input": dict() as tool_input,
            "tool_response": output,
        }:
            caller = calling(payload, read.head)
            return AfterTool(
                SessionId(session),
                Path(cwd),
                caller,
                vendor_free(tools, name),
                tool_input,
                output,
                context_size(
                    transcript(payload.get("transcript_path"), caller, read.tail)
                ),
                harness=HARNESS,
                transcript=session_transcript,
                call=parse_call(payload.get("tool_use_id")),
            )
        case {
            "hook_event_name": "PermissionDenied",
            "session_id": str(session),
            "cwd": str(cwd),
            "tool_name": str(name),
            "tool_input": dict() as tool_input,
            "reason": str(reason),
        }:
            return ToolDenied(
                SessionId(session),
                Path(cwd),
                calling(payload, read.head),
                denied_call(vendor_free(tools, name), tool_input, ToolName(name)),
                Reviewer(reviewer_verdict(reason)),
                reason,
                harness=HARNESS,
                transcript=session_transcript,
                call=parse_call(payload.get("tool_use_id")),
            )
        case {
            "hook_event_name": "SubagentStart",
            "session_id": str(session),
            "cwd": str(cwd),
        }:
            match calling(payload, read.head):
                case Spawned(agent=agent):
                    return AgentStart(
                        SessionId(session),
                        Path(cwd),
                        agent,
                        harness=HARNESS,
                        transcript=session_transcript,
                    )
                case Root():
                    raise ValueError("a SubagentStart names no agent_id")
        case {
            "hook_event_name": "UserPromptExpansion",
            "session_id": str(session),
            "cwd": str(cwd),
            "command_name": str(skill),
        }:
            return PromptExpansion(
                SessionId(session),
                Path(cwd),
                calling(payload, read.head),
                SkillName(skill),
                typed_args(payload),
                harness=HARNESS,
                transcript=session_transcript,
            )
        case {
            "hook_event_name": "SubagentStop" | "Stop",
            "session_id": str(session),
            "cwd": str(cwd),
        }:
            caller = calling(payload, read.head)
            own = transcript(payload.get("transcript_path"), caller, read.whole)
            stopped = spanned(own, caller)
            return AgentStop(
                SessionId(session),
                Path(cwd),
                caller,
                running_agents(payload.get("background_tasks")),
                harness=HARNESS,
                transcript=session_transcript,
                response_model=answering_model(stopped),
                final_message=closing_message(payload, caller, read.tail),
                waits=lead_waits(
                    payload.get("transcript_path"), caller, read.backwards
                ),
                requests=logged_requests(own),
                messages=said(payload.get("transcript_path"), caller, read.human),
            )
        case {
            "hook_event_name": "StopFailure",
            "session_id": str(session),
            "cwd": str(cwd),
        }:
            return AgentError(
                SessionId(session),
                Path(cwd),
                calling(payload, read.head),
                error_kind(payload.get("error")),
                error_detail(payload),
                harness=HARNESS,
                transcript=session_transcript,
            )
        case {
            "hook_event_name": "SessionEnd",
            "session_id": str(session),
            "cwd": str(cwd),
        }:
            return SessionEnded(
                SessionId(session),
                Path(cwd),
                end_reason(payload.get("reason")),
                harness=HARNESS,
                transcript=session_transcript,
                messages=said(payload.get("transcript_path"), Root(None), read.human),
                context_peak=context_peak(
                    # The main agent's: its role picks no transcript.
                    transcript(payload.get("transcript_path"), Root(None), read.whole)
                ),
            )
        case _:
            raise ValueError(
                "not a SessionStart, PreToolUse, PostToolUse, PostToolUseFailure, PermissionDenied, SubagentStart, UserPromptExpansion, SubagentStop, Stop, StopFailure or SessionEnd event"
            )


# How a PermissionDenied's `reason` starts when auto mode judged nothing
# (https://code.claude.com/docs/en/hooks#permissiondenied). More text may
# follow either.
NO_VERDICT = "Auto mode could not evaluate this action"
UNAVAILABLE = "Classifier unavailable"
# The rule a denial opens with: "[Destructive or Unwanted Actions] ...".
NAMED_RULE = re.compile(r"\[([^\]]+)\]")


def reviewer_verdict(reason: str) -> ReviewerVerdict:
    """Auto mode's verdict, from the words Claude gives. No complete list of
    them exists, so a text not known here is a denial that names no rule."""
    match reason:
        case _ if reason.startswith(NO_VERDICT):
            return NoVerdict()
        case _ if reason.startswith(UNAVAILABLE):
            return Unavailable()
        case _:
            return Denied(named_rule(reason))


def named_rule(reason: str) -> RuleName | None:
    """The rule in the brackets `reason` opens with, unless blank or of more
    than one line."""
    match NAMED_RULE.match(reason):
        case re.Match() as found:
            rule = found[1]
            one_line = rule.splitlines() == [rule]
            return RuleName(rule) if one_line and rule.strip() else None
        case None:
            return None


# Claude's StopFailure `error` -> its neutral kind. A value Claude adds later
# is `unknown` (error_kind), never a failed hook.
CLAUDE_ERRORS: Mapping[str, ErrorKind] = {
    "rate_limit": ErrorKind.RATE_LIMITED,
    "authentication_failed": ErrorKind.AUTH_FAILED,
    "oauth_org_not_allowed": ErrorKind.AUTH_FAILED,
    "cloud_credential_error": ErrorKind.AUTH_FAILED,
    "account_on_hold": ErrorKind.ACCOUNT_BLOCKED,
    "billing_error": ErrorKind.ACCOUNT_BLOCKED,
    "invalid_request": ErrorKind.INVALID_REQUEST,
    "model_not_found": ErrorKind.INVALID_REQUEST,
    "server_error": ErrorKind.SERVER_ERROR,
    "max_output_tokens": ErrorKind.OUTPUT_LIMIT,
    "unknown": ErrorKind.UNKNOWN,
}

# Claude's SessionEnd `reason` -> its neutral reason; any other is `other`.
CLAUDE_END_REASONS: Mapping[str, EndReason] = {
    "clear": EndReason.CLEARED,
    "resume": EndReason.RESUMED,
    "logout": EndReason.LOGGED_OUT,
    "prompt_input_exit": EndReason.EXITED,
    "other": EndReason.OTHER,
}


def error_kind(error: Json) -> ErrorKind:
    match error:
        case str():
            return CLAUDE_ERRORS.get(error, ErrorKind.UNKNOWN)
        case _:
            return ErrorKind.UNKNOWN


def end_reason(reason: Json) -> EndReason:
    match reason:
        case str():
            return CLAUDE_END_REASONS.get(reason, EndReason.OTHER)
        case _:
            return EndReason.OTHER


def error_detail(payload: JsonObject) -> str:
    """A StopFailure's error text: Claude puts it in `last_assistant_message`,
    with `error_details` beside it at some errors."""
    match payload:
        case {"last_assistant_message": str(text)} if text.strip():
            return text
        case {"error_details": str(text)}:
            return text
        case _:
            return ""


def parse_model(model: Json) -> Model | None:
    """The model a session start names; Claude leaves it out at some starts.
    Claude names no provider."""
    match model:
        case None:
            return None
        case str(name):
            return Model(ModelId(name), None)
        case _:
            raise ValueError(f"model {model!r} is not a string")


def parse_call(tool_use_id: Json) -> CallId | None:
    match tool_use_id:
        case None:
            return None
        case str(call):
            return CallId(call)
        case _:
            raise ValueError(f"tool_use_id {tool_use_id!r} is not a string")


def typed_args(payload: JsonObject) -> str | None:
    """The words the person typed after a `/<command>`. An MCP prompt's
    arguments (`expansion_type` `mcp_prompt`) are no typed words: none."""
    match payload:
        case {"expansion_type": "slash_command", "command_args": str(args)}:
            return args
        case _:
            return None


def calling(payload: JsonObject, read: ReadLines) -> Caller:
    """The caller, a subagent with the prompt it was spawned with: the text
    of line 0 of its own transcript. Claude's hooks never send the prompt, so
    this reads an undocumented transcript format: a line 0 that does not
    match, or none yet, gives no prompt."""
    match parse_caller(payload), payload.get("transcript_path"):
        case Spawned(agent=Agent(id=str(agent_id)) as agent), str(main):
            own = subagent_transcript(main, agent_id)
            return Spawned(replace(agent, prompt=spawn_prompt(read(own))))
        case caller, _:
            return caller


def spawn_prompt(lines: Sequence[bytes]) -> str | None:
    """The prompt line 0 holds: a `user` line whose content is the prompt's
    text, as Claude writes it before the agent's first request. A line 0
    still being written does not parse, so it gives none."""
    match lines:
        case [first, *_]:
            try:
                parsed = parse_json(first.decode())
            except ValueError:
                return None
        case _:
            return None
    match parsed:
        case {"type": "user", "message": {"content": str(prompt)}}:
            return prompt
        case _:
            return None


def parse_caller(payload: JsonObject) -> Caller:
    """Claude names a subagent by `agent_id` and its type, `agent_type`. The
    lead has no `agent_id`: under `--agent` (or settings' `agent`) its
    `agent_type` is the role it was started as, and it is still the lead. A
    subagent whose type is null or missing is one with no role, and one whose
    id is null has neither id nor role."""
    match payload:
        case {"agent_id": str(agent_id)}:
            return Spawned(Agent(AgentId(agent_id), agent_type(payload)))
        case {"agent_id": None}:
            return Spawned(Agent(None, None))
        case {"agent_id": agent_id}:
            raise ValueError(f"agent_id {agent_id!r} is not a string")
        case _:
            return Root(agent_type(payload))


def agent_type(payload: JsonObject) -> Role | None:
    match payload.get("agent_type"):
        case str(role):
            return Role(role)
        case None:
            return None
        case role:
            raise ValueError(f"agent_type {role!r} is not a string")


def running_agents(tasks: Json) -> tuple[AgentId, ...]:
    """The subagents among a stop's `background_tasks` that still run; none
    when Claude sends no list. A background shell is a task too, but no agent."""
    match tasks:
        case None:
            return ()
        case list():
            return tuple(
                AgentId(task_id)
                for task in tasks
                if isinstance(task, dict)
                and task.get("type") == "subagent"
                and task.get("status") == "running"
                and isinstance(task_id := task.get("id"), str)
            )
        case _:
            raise ValueError(f"background_tasks {tasks!r} is not a list")


def vendor_free(tools: ToolNames, name: str) -> Tool:
    return tools.get(name, Tool.OTHER)


# ---- The transcript ----------------------------------------------------------------


@dataclass(frozen=True, slots=True)
class ToolUse:
    id: str
    name: str
    input: JsonObject


@dataclass(frozen=True, slots=True)
class ModelLine:
    """One content block of a model call: the transcript writes each block as
    its own line, every one with the call's usage. `input` is all the
    context the call sent, None unless it reports every count of it;
    `context` is the context it sent from the counts it reports, 0 with none;
    `texts` the text it wrote, none blank; `model` the model that answered,
    None when the line names none or Claude wrote the line itself.
    `request_id` is the call's `requestId`, None on a line Claude wrote
    itself; `request` the call in the contract's per-request terms, None
    when the line lacks a fact it needs."""

    request_id: RequestId | None
    input: int | None
    context: int
    tool_uses: list[ToolUse]
    texts: list[str]
    model: ModelId | None
    request: Request | None


def transcript(path: Json, caller: Caller, read: ReadLines) -> list[ModelLine]:
    """The model calls in the tail of the transcript of the agent that called.

    `transcript_path` always names the main session's. A subagent's, at any
    depth, sits under the session's own directory, named after its `agent_id`;
    one with no id has none to find.
    """
    match path, caller:
        case str(main), Root():
            own = Path(main)
        case _, Spawned(agent=Agent(id=None)):
            return []
        case str(main), Spawned(agent=Agent(id=str(agent_id))):
            own = subagent_transcript(main, agent_id)
        case _:
            return []
    return [line for raw in read(own) if (line := parse_model_line(raw)) is not None]


def subagent_transcript(main: str, agent_id: str) -> Path:
    return Path(main).with_suffix("") / "subagents" / f"agent-{agent_id}.jsonl"


def head_lines(path: Path) -> list[bytes]:
    """The file's first line alone; none when it cannot be read, as
    tail_lines."""
    try:
        with path.open("rb") as file:
            return file.readline().splitlines()
    except OSError:
        return []


def tail_lines(path: Path) -> list[bytes]:
    """The file's last TAIL_BYTES as lines, the first maybe partial; none when
    it cannot be read, for the facts it gives are optional."""
    try:
        with path.open("rb") as file:
            _ = file.seek(0, os.SEEK_END)
            _ = file.seek(max(0, file.tell() - TAIL_BYTES))
            return file.read().splitlines()
    except OSError:
        return []


# A block of lines_backwards: a wait logs a failed attempt every 30 s, so a
# long one spans many.
BACK_BLOCK_BYTES = 64 * 1024


def lines_backwards(path: Path, block: int = BACK_BLOCK_BYTES) -> Iterator[bytes]:
    """The file's lines newest first, a block at a time from its end, so a
    caller that stops early reads only the tail; none past a read error, as
    tail_lines."""
    try:
        with path.open("rb") as file:
            end = file.seek(0, os.SEEK_END)
            # The start of the oldest line read so far, maybe partial.
            head = b""
            while end > 0:
                start = max(0, end - block)
                _ = file.seek(start)
                first, *rest = (file.read(end - start) + head).split(b"\n")
                end, head = start, first
                yield from reversed(rest)
            yield head
    except OSError:
        return


def whole_lines(path: Path) -> list[bytes]:
    """The whole file as lines; none when it cannot be read, as tail_lines."""
    try:
        return path.read_bytes().splitlines()
    except OSError:
        return []


def spanned(lines: list[ModelLine], caller: Caller) -> list[ModelLine]:
    """The model calls a span's model is read from: a subagent's own, from its whole
    transcript, for its subagents write their own. The lead runs no span, so
    it has none."""
    match caller:
        case Root():
            return []
        case Spawned():
            return lines


def answering_model(lines: list[ModelLine]) -> ModelId | None:
    """The model that answered the agent's requests: the last one a call
    names, None when none does."""
    return next(
        (line.model for line in reversed(lines) if line.model is not None), None
    )


def closing_message(payload: JsonObject, caller: Caller, read: ReadLines) -> str | None:
    """The stopping agent's closing text, None when it left none. Claude's
    `last_assistant_message` is the report after a hand-back (observed on
    2.1.357), else the text the agent ended on. With none sent, the last text
    of its own transcript stands in. That read is lossy: the hook may run
    before Claude flushed the last line, so an older text, or none, may stand
    in for it."""
    match payload.get("last_assistant_message"):
        case str(said) if said.strip():
            return said
        case None | str():
            own = transcript(payload.get("transcript_path"), caller, read)
            return last_text(reversed(own))
        case said:
            raise ValueError(f"last_assistant_message {said!r} is not a string")


def lead_waits(
    path: Json, caller: Caller, read: ReadBackwards
) -> tuple[WatchdogWait, ...]:
    """The watchdog's waits in the lead's last turn. A subagent's are not on
    disk: its stop carries none."""
    match path, caller:
        case str(main), Root():
            return turn_waits(read(Path(main)))
        case _:
            return ()


def last_text(newest_first: Iterable[ModelLine]) -> str | None:
    """It takes no line before the one that holds the text."""
    return next(
        (text for line in newest_first for text in reversed(line.texts)),
        None,
    )


def context_peak(lines: list[ModelLine]) -> int | None:
    """The most context one request sent: the largest `input` of a request,
    None when none reports it."""
    return max(
        (line.input for line in requests(lines) if line.input is not None),
        default=None,
    )


def logged_requests(lines: list[ModelLine]) -> tuple[Request, ...]:
    """The agent's requests in the contract's terms, each once, in the order
    they began; one that lacks a fact the contract needs is left out."""
    return tuple(line.request for line in requests(lines) if line.request is not None)


def requests(lines: list[ModelLine]) -> list[ModelLine]:
    """Each request's last line, in the order the requests began. Claude
    writes a line per content block, each with the request's usage, so any
    one stands for it; the last is the newest. A line with no request id
    names no request: Claude wrote it itself (`<synthetic>`)."""
    last = {line.request_id: line for line in lines if line.request_id is not None}
    return list(last.values())


def shell_history(
    lines: list[ModelLine], tools: ToolNames, skip: Json
) -> tuple[str, ...]:
    """The agent's shell commands, oldest first, but for `skip`, the id of the
    call under judgement, which the transcript may already hold."""
    return tuple(
        command
        for line in lines
        for use in line.tool_uses
        if use.id != skip
        for command in shell_command(use, tools)
    )


def shell_command(use: ToolUse, tools: ToolNames) -> Iterator[str]:
    match use:
        case ToolUse(name=name, input={"command": str(command)}) if (
            vendor_free(tools, name) == Tool.SHELL
        ):
            yield command
        case _:
            pass


def context_size(lines: list[ModelLine]) -> ContextSize | None:
    """The newest call's context, and that of the last call before it that ran
    a tool: the last one a tool result followed, so the last a hook saw."""
    sizes: dict[RequestId, int] = {}
    ran_tool: set[RequestId] = set()
    for line in reversed(lines):
        match line:
            case ModelLine(str() as request_id, _, tokens, uses) if tokens > 0:
                _ = sizes.setdefault(request_id, tokens)
                if uses:
                    ran_tool.add(request_id)
            case _:
                pass
    match list(sizes):
        case [newest, *older]:
            previous = next((sizes[call] for call in older if call in ran_tool), None)
            return ContextSize(sizes[newest], previous)
        case _:
            return None


def parse_model_line(line: bytes) -> ModelLine | None:
    """None for any other line, and for a partial one of a tail or a running write."""
    try:
        parsed = parse_json(line.decode())
    except ValueError:
        return None
    match parsed:
        case {"type": "assistant", "message": dict() as message} as logged:
            request_id = logged.get("requestId")
            return ModelLine(
                RequestId(request_id)
                if isinstance(request_id, str) and request_id
                else None,
                sent_tokens(message.get("usage")),
                context_tokens(message.get("usage")),
                [
                    use
                    for block in as_blocks(message.get("content"))
                    for use in tool_use(block)
                ],
                [
                    text
                    for block in as_blocks(message.get("content"))
                    for text in text_of(block)
                ],
                answered_by(message.get("model")),
                logged_request(logged, message),
            )
        case _:
            return None


def logged_request(logged: JsonObject, message: JsonObject) -> Request | None:
    """The request a model call's line logs, Claude's own counts: None for a
    line Claude wrote itself, and for one lacking its time, model or a count
    the contract needs."""
    match (
        logged.get("requestId"),
        logged.get("timestamp"),
        answered_by(message.get("model")),
        message.get("usage"),
    ):
        case str(request_id), str(timestamp), str() as model, dict() as usage if (
            request_id and (time := zoned_time(timestamp)) is not None
        ):
            return claude_request(
                RequestId(request_id),
                time,
                model,
                effort_of(logged.get("effort")),
                usage,
            )
        case _:
            return None


def claude_request(
    request_id: RequestId,
    time: datetime,
    model: ModelId,
    effort: Effort | None,
    usage: JsonObject,
) -> Request | None:
    """The request from Claude's `usage`, None when a count it must report
    is missing. `cache_creation` splits the writes by lifetime and
    `output_tokens_details` names the thinking, which `output_tokens` holds."""
    split = as_object(usage.get("cache_creation"))
    details = as_object(usage.get("output_tokens_details"))
    match (
        claude_count(usage, "input_tokens"),
        claude_count(usage, "cache_read_input_tokens"),
        claude_count(usage, "cache_creation_input_tokens"),
        claude_count(usage, "output_tokens"),
    ):
        case int() as fresh, int() as read, int() as written, int() as output:
            return Request(
                request_id,
                time,
                model,
                ByHook(effort),
                input=fresh,
                cache_read=read,
                cache_write=written,
                output=output,
                cache_write_5m=claude_count(split, "ephemeral_5m_input_tokens"),
                cache_write_1h=claude_count(split, "ephemeral_1h_input_tokens"),
                reasoning=claude_count(details, "thinking_tokens"),
            )
        case _:
            return None


def effort_of(effort: Json) -> Effort | None:
    match effort:
        case str() if effort:
            return Effort(effort)
        case _:
            return None


def as_object(value: Json) -> JsonObject:
    match value:
        case dict():
            return value
        case _:
            return {}


# The model Claude Code names on a line it wrote itself, such as an API
# error's: no model answered it.
SYNTHETIC_MODEL = "<synthetic>"


def answered_by(model: Json) -> ModelId | None:
    match model:
        case str() if model and model != SYNTHETIC_MODEL:
            return ModelId(model)
        case _:
            return None


def sent_tokens(usage: Json) -> int | None:
    """All the context a request sent. Claude's `input_tokens` leaves out what
    the cache read and wrote, so this adds both, and is known only when all
    three are."""
    match usage:
        case dict() as counts:
            fresh, read, written = (
                claude_count(counts, key)
                for key in (
                    "input_tokens",
                    "cache_read_input_tokens",
                    "cache_creation_input_tokens",
                )
            )
            match fresh, read, written:
                case int(), int(), int():
                    return fresh + read + written
                case _:
                    return None
        case _:
            return None


def context_tokens(usage: Json) -> int:
    """All the context a call sent, from the counts it reports: fresh input
    plus what the cache read and wrote. Unlike `sent_tokens`, a call that
    leaves a count out still sizes its context: the guard needs one."""
    match usage:
        case dict() as counts:
            return sum(
                tokens
                for key in (
                    "input_tokens",
                    "cache_read_input_tokens",
                    "cache_creation_input_tokens",
                )
                if (tokens := claude_count(counts, key)) is not None
            )
        case _:
            return 0


def claude_count(counts: JsonObject, key: str) -> int | None:
    match counts.get(key):
        case int(count) if not isinstance(count, bool) and count >= 0:
            return count
        case _:
            return None


def as_blocks(content: Json) -> list[Json]:
    match content:
        case list():
            return content
        case _:
            return []


def tool_use(block: Json) -> Iterator[ToolUse]:
    match block:
        case {
            "type": "tool_use",
            "id": str(use_id),
            "name": str(name),
            "input": dict() as tool_input,
        }:
            yield ToolUse(use_id, name, tool_input)
        case _:
            pass


def text_of(block: Json) -> Iterator[str]:
    match block:
        case {"type": "text", "text": str(text)} if text.strip():
            yield text
        case _:
            pass


# ---- The person's messages ---------------------------------------------------------
#
# `origin.kind` `human` marks them, on a `user` line or, for one typed while
# the agent worked, on a `queued_command` attachment. That format is
# undocumented (Claude Code 2.1.357): a line that does not match is skipped.

# JSON escapes a quote inside a string, so no text holds these bytes.
HUMAN_MARK = b'"human"'
TYPED_SKILL = re.compile(
    r"<command-name>/?([^<]+)</command-name>(?:.*?<command-args>(.*)</command-args>)?",
    re.DOTALL,
)


def human_lines(path: Path) -> list[bytes]:
    """The lines holding HUMAN_MARK, oldest first; none when the file cannot
    be read. It runs on every tool call, so it splits no other line: about
    30 ms on 50 MB."""
    try:
        data = path.read_bytes()
    except OSError:
        return []
    lines: list[bytes] = []
    at = data.find(HUMAN_MARK)
    while at >= 0:
        end = data.find(b"\n", at)
        end = len(data) if end < 0 else end
        lines.append(data[data.rfind(b"\n", 0, at) + 1 : end])
        at = data.find(HUMAN_MARK, end)
    return lines


def said(path: Json, caller: Caller, read: ReadLines) -> tuple[HumanMessage, ...]:
    """The person's messages to the lead; a subagent's event carries none."""
    match path, caller:
        case str(main), Root():
            found = (human_message(raw) for raw in read(Path(main)))
            return tuple(message for message in found if message is not None)
        case _:
            return ()


def human_message(raw: bytes) -> HumanMessage | None:
    try:
        line = parse_json(raw.decode())
    except ValueError:
        return None
    match line:
        case {
            "type": "user",
            "uuid": str(message_id),
            "timestamp": str(at),
            "origin": {"kind": "human"},
            "message": {"content": content},
        }:
            pass
        case {
            "type": "attachment",
            "timestamp": str(at),
            "attachment": {
                "type": "queued_command",
                "source_uuid": str(message_id),
                "origin": {"kind": "human"},
                "prompt": content,
            },
        }:
            pass
        case _:
            return None
    text, sent = typed_text(content), zoned_time(at)
    if not message_id or not text.strip() or sent is None:
        return None
    return HumanMessage(MessageId(message_id), text, sent)


def typed_text(content: Json) -> str:
    """The words as typed: Claude logs a typed `/skill args` as tags."""
    match content:
        case str():
            text = content
        case _:
            text = "\n".join(
                "[image]" if as_object(block).get("type") == "image" else words
                for block in as_blocks(content)
                for words in (list(text_of(block)) or [""])
                if words or as_object(block).get("type") == "image"
            )
    match TYPED_SKILL.search(text) if text.startswith("<command-") else None:
        case None:
            return text
        case skill:
            return f"/{skill[1]} {skill[2] or ''}".rstrip()


# ---- Watchdog waits ----------------------------------------------------------------
#
# With CLAUDE_CODE_RETRY_WATCHDOG, Claude Code retries a request that failed,
# a 429 or 529, every 30 s until it goes through, and no hook fires meanwhile.
# Only the main transcript tells: a line per failed attempt,
#
#     {"type": "system", "subtype": "api_error", "timestamp": ...,
#      "error": {"status": 429, ...}, "retryAttempt": ..., ...}
#
# and the next `assistant` line is the reply that ended the wait. That format
# is undocumented (Claude Code 2.1.332): a line that does not match is
# skipped, never an error, and a change shows as no waits.


@dataclass(frozen=True, slots=True)
class Prompt:
    """A person's prompt: the turn begins."""


@dataclass(frozen=True, slots=True)
class FailedAttempt:
    """A request the watchdog retries failed, with this HTTP status, None
    when it got no response. A status no HTTP one drops its wait
    (watchdog_wait)."""

    at: datetime
    status: int | None


@dataclass(frozen=True, slots=True)
class Reply:
    at: datetime


type TurnLine = Prompt | FailedAttempt | Reply


def turn_waits(newest_first: Iterable[bytes]) -> tuple[WatchdogWait, ...]:
    """The waits since the last prompt, oldest first, from a transcript's
    lines newest first: it takes none before that prompt."""
    turn: list[FailedAttempt | Reply] = []
    for raw in newest_first:
        match turn_line(raw):
            case Prompt():
                break
            case FailedAttempt() | Reply() as line:
                turn.append(line)
            case None:
                pass
    return waits_in(turn[::-1])


def waits_in(turn: Sequence[FailedAttempt | Reply]) -> tuple[WatchdogWait, ...]:
    """Each run of failed attempts with no reply among them is one wait,
    ended by the reply after it, or by its last attempt when the turn ended
    with none."""
    waits: list[WatchdogWait | None] = []
    attempts: list[FailedAttempt] = []
    for line in turn:
        match line:
            case FailedAttempt():
                attempts.append(line)
            case Reply(at=at):
                waits.append(wait_of(attempts, at))
                attempts = []
    if attempts:
        waits.append(wait_of(attempts, attempts[-1].at))
    return tuple(wait for wait in waits if wait is not None)


def wait_of(attempts: Sequence[FailedAttempt], end: datetime) -> WatchdogWait | None:
    """The wait these attempts made, None when there were none. A wait no
    attempt of which got a status is skipped: the network was down, and the
    kernel takes a wait only with its status."""
    match attempts, [a.status for a in attempts if a.status is not None]:
        case [first, *_], [*_, status]:
            return watchdog_wait(first.at, end, len(attempts), status)
        case _:
            return None


def turn_line(raw: bytes) -> TurnLine | None:
    """None for any line that is no prompt, failed attempt or reply, and for
    a partial one."""
    try:
        parsed = parse_json(raw.decode())
    except ValueError:
        return None
    match parsed:
        case {"type": "user", "message": {"content": content}} if parsed.get(
            "isMeta"
        ) is not True and is_prompt(content):
            return Prompt()
        case {
            "type": "system",
            "subtype": "api_error",
            "timestamp": str(at),
            "error": dict() as error,
        } if (time := zoned_time(at)) is not None:
            return FailedAttempt(time, http_status(error))
        case {"type": "assistant", "timestamp": str(at)} if (
            time := zoned_time(at)
        ) is not None:
            return Reply(time)
        case _:
            return None


def is_prompt(content: Json) -> bool:
    """A person's words, not a tool's result, which Claude logs as the user's too."""
    match content:
        case str():
            return True
        case list() if content:
            return not any(
                isinstance(block, dict) and block.get("type") == "tool_result"
                for block in content
            )
        case _:
            return False


def zoned_time(timestamp: str) -> datetime | None:
    """None for a timestamp that is no time with a zone."""
    try:
        time = datetime.fromisoformat(timestamp)
    except ValueError:
        return None
    return None if time.tzinfo is None else time


def http_status(error: JsonObject) -> int | None:
    match error.get("status"):
        case int(status) if not isinstance(status, bool):
            return status
        case _:
            return None


def verdict_to_claude(verdict: Verdict) -> JsonObject:
    """Claude's PreToolUse output. An allow sets no permissionDecision: an
    `allow` there would skip Claude's own permission check, and Claude applies
    an updatedInput without one."""
    match verdict:
        case Allow(context=context, updated_input=updated):
            rewrite: JsonObject = {} if updated is None else {"updatedInput": updated}
            return specific("PreToolUse", context, rewrite)
        case Deny(reason=reason, context=context):
            return specific(
                "PreToolUse",
                context,
                {"permissionDecision": "deny", "permissionDecisionReason": reason},
            )


def note_to_claude(event: Observed, note: Note) -> JsonObject:
    match event:
        case SessionStart():
            return specific("SessionStart", note.context, {})
        case AfterTool():
            return specific("PostToolUse", note.context, {})
        case AgentStart():
            return specific("SubagentStart", note.context, {})
        case PromptExpansion():
            return specific("UserPromptExpansion", note.context, {})
        # Any context or decision at SubagentStop or Stop keeps the agent
        # going, so a stop is only ever let through.
        case AgentStop():
            return {}
        # Claude ignores what a StopFailure or SessionEnd hook prints.
        case AgentError() | SessionEnded():
            return {}


def specific(event: str, context: str | None, fields: JsonObject) -> JsonObject:
    extra: JsonObject = {} if context is None else {"additionalContext": context}
    if not fields and not extra:
        return {}
    return {"hookSpecificOutput": {"hookEventName": event} | fields | extra}


if __name__ == "__main__":
    main()
