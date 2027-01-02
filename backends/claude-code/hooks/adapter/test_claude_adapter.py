"""agent-hook-claude: Claude's hook JSON in, the neutral event to the hooks,
their folded result back as Claude's output. Payloads are shaped as Claude Code
sends them (https://code.claude.com/docs/en/hooks)."""

import fcntl
import json
import os
import socket
import subprocess
import sys
import time
from collections.abc import Callable, Iterator
from dataclasses import dataclass
from datetime import UTC, datetime, timedelta
from itertools import pairwise
from pathlib import Path
from random import Random
from typing import cast

import pytest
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
    Denied,
    Deny,
    Effort,
    EndReason,
    ErrorKind,
    ExitCode,
    Harness,
    HumanMessage,
    Interrupted,
    Json,
    JsonObject,
    MessageId,
    Model,
    ModelId,
    Note,
    NoVerdict,
    Observed,
    Other,
    OtherCall,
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
    ShellCall,
    SkillName,
    Source,
    Spawned,
    Tool,
    ToolDenied,
    ToolName,
    Unavailable,
    Verdict,
    WatchdogWait,
    caller,
    emit_event,
    parse_event,
    parse_transcript,
    tool_call_line,
    watchdog_wait,
)
from claude_adapter import (
    CLAUDE_ERRORS,
    HARNESS,
    TAIL_BYTES,
    Lead,
    ReadLines,
    Reads,
    Wait,
    answering_model,
    classify_error,
    hold_sibling,
    human_lines,
    launched_in,
    lines_backwards,
    note_to_claude,
    parse_claude,
    parse_model_line,
    parse_tools,
    shell_setup,
    tool_call_ended,
    turn,
    turn_waits,
    verdict_to_claude,
)
from hook_programs import RECORD, declared
from hypothesis import given
from hypothesis import strategies as st
from json_strategies import ERROR_FORM, json_values
from recorded_events import recorded, recorded_all, recorded_transcripts
from transcript_fixtures import (
    REQUESTS_TURN,
    THINKING,
    WATCHDOG_TURN,
    api_error,
    assistant,
    bash,
    human,
    logged_call,
    meta,
    model_call,
    prompt,
    queued,
    read,
    reply,
    tool_result,
    write_transcript,
)

# The built adapter and the tool table it is deployed with (codegen/tools.nix).
ADAPTER = os.environ["AGENT_HOOK_CLAUDE"]
TOOLS_FILE = os.environ["AGENT_HOOK_CLAUDE_TOOLS"]

TOOLS = parse_tools(
    json.dumps(
        {
            "shell": ["Bash"],
            "delegate": ["Agent"],
            "handback": ["SubagentHandback"],
            "web": ["WebFetch", "WebSearch"],
        }
    )
)

COMMON: JsonObject = {
    "session_id": "abc123",
    "transcript_path": "/home/u/.claude/projects/p/abc123.jsonl",
    "cwd": "/work/repo",
    "permission_mode": "default",
}
WORKER: JsonObject = {"agent_id": "a1b2", "agent_type": "implementer"}

SESSION_START: JsonObject = {
    **COMMON,
    "hook_event_name": "SessionStart",
    "source": "compact",
    "model": "claude-opus-5-5",
}
SPAWN: JsonObject = {
    **COMMON,
    "hook_event_name": "PreToolUse",
    "tool_name": "Agent",
    "tool_input": {
        "description": "Implement slice 1",
        "prompt": "Fuel: Max",
        "subagent_type": "implementer",
    },
    "tool_use_id": "toolu_01",
}
HANDBACK: JsonObject = {
    **COMMON,
    **WORKER,
    "hook_event_name": "PreToolUse",
    "tool_name": "SubagentHandback",
    "tool_input": {"message": "READY commit abc"},
    "tool_use_id": "toolu_02",
}
RECORDED_STARTS = recorded_all("SubagentStart")
RECORDED_EXPANSIONS = recorded_all("UserPromptExpansion")
RECORDED_STOPS = recorded_all("SubagentStop")
RECORDED_LEAD_STOPS = recorded_all("Stop")
SUBAGENT_START = recorded("SubagentStart")
TYPED_SKILL = recorded("UserPromptExpansion")
# The lead's stop, as Claude Code's hooks docs show it: no agent_id, and the
# session's background tasks, a shell and a finished agent among them.
LEAD_STOP: JsonObject = {
    **COMMON,
    "hook_event_name": "Stop",
    "stop_hook_active": False,
    "background_tasks": [
        {"id": "b1", "type": "subagent", "status": "running", "agent_type": "fixer"},
        {"id": "b2", "type": "subagent", "status": "completed"},
        {"id": "s1", "type": "shell", "status": "running"},
    ],
}
RAN: JsonObject = {
    **COMMON,
    **WORKER,
    "hook_event_name": "PostToolUse",
    "tool_name": "Bash",
    "tool_input": {"command": "gh pr create --draft", "description": "Open the PR"},
    "tool_response": {
        "stdout": "https://github.com/o/r/pull/7\n",
        "stderr": "",
        "interrupted": False,
    },
    "tool_use_id": "toolu_03",
}
LEAD_RAN: JsonObject = {k: v for k, v in RAN.items() if k not in WORKER}
# A call auto mode blocked, with the keys the contract's snapshot.json records.
LEAD_DENIED: JsonObject = {
    **COMMON,
    "permission_mode": "auto",
    "hook_event_name": "PermissionDenied",
    "tool_name": "Bash",
    "tool_input": {"command": "make deploy", "description": "Deploy"},
    "tool_use_id": "toolu_10",
    "reason": "[Destructive or Unwanted Actions] It deploys unreviewed code.",
}
WORKER_DENIED: JsonObject = LEAD_DENIED | WORKER


# ---- Transcripts, as Claude Code writes them: one line per content block ----------

MAIN_TRANSCRIPT = Path("/home/u/.claude/projects/p/abc123.jsonl")
WORKER_TRANSCRIPT = Path("/home/u/.claude/projects/p/abc123/subagents/agent-a1b2.jsonl")


def transcripts(by_path: dict[Path, list[JsonObject]]) -> Reads:
    """A fake disk: each path's lines, its tail the whole of it; any other
    path cannot be read."""
    return on_disk(
        lambda path: [json.dumps(line).encode() for line in by_path.get(path, [])]
    )


def on_disk(read: ReadLines) -> Reads:
    """Files small enough that their tail is the whole file; their head reads
    every line, of which the adapter takes the first."""
    return Reads(read, read, lambda path: reversed(read(path)), read, read)


NO_TRANSCRIPT = transcripts({})


# A StopFailure and a SessionEnd as Claude Code 2.1.332 sent them in a live
# probe: a subagent whose model does not exist, and the session's end.
SUBAGENT_FAILED: JsonObject = {
    "session_id": "d603f942-1831-4d8a-96c9-4c6bb0af1d7f",
    "transcript_path": "/home/u/.claude/projects/p/d603f942-1831-4d8a-96c9-4c6bb0af1d7f.jsonl",
    "cwd": "/work/probe",
    "prompt_id": "50bd6422-880c-49b1-9c0a-e236f9baa520",
    "agent_id": "a7574cbf10c57090f",
    "agent_type": "bad-child",
    "effort": {"level": "high"},
    "hook_event_name": "StopFailure",
    "error": "model_not_found",
    "last_assistant_message": "There's an issue with the selected model (claude-nonexistent-9-9). It may not exist or you may not have access to it. Run --model to pick a different model.",
}
LEAD_FAILED: JsonObject = {
    k: v for k, v in SUBAGENT_FAILED.items() if k not in ("agent_id", "agent_type")
}
SESSION_END: JsonObject = {
    "session_id": "d603f942-1831-4d8a-96c9-4c6bb0af1d7f",
    "transcript_path": "/home/u/.claude/projects/p/d603f942-1831-4d8a-96c9-4c6bb0af1d7f.jsonl",
    "cwd": "/work/probe",
    "prompt_id": "50bd6422-880c-49b1-9c0a-e236f9baa520",
    "hook_event_name": "SessionEnd",
    "reason": "other",
}


SHELL_CALL: JsonObject = {
    **COMMON,
    **WORKER,
    "hook_event_name": "PreToolUse",
    "tool_name": "Bash",
    "tool_input": {"command": "gh pr checks 7"},
    "tool_use_id": "toolu_09",
}
WORKER_SO_FAR = [
    *model_call("m1", 40_000, bash("toolu_05", "git status"), read("toolu_06")),
    tool_result("toolu_05"),
    *model_call("m2", 60_000, bash("toolu_07", "gh pr checks 7")),
    tool_result("toolu_07"),
    *model_call("m3", 70_000, bash("toolu_09", "gh pr checks 7")),
]


def test_a_shell_call_carries_the_agents_earlier_commands_oldest_first() -> None:
    disk = transcripts({WORKER_TRANSCRIPT: WORKER_SO_FAR})

    event = parse_claude(SHELL_CALL, TOOLS, disk)

    assert isinstance(event, BeforeTool)
    assert event.history == ("git status", "gh pr checks 7")


def test_the_lead_reads_its_history_from_the_main_transcript() -> None:
    lead_call = {k: v for k, v in SHELL_CALL.items() if k not in WORKER}
    disk = transcripts(
        {MAIN_TRANSCRIPT: model_call("m1", 1_000, bash("toolu_01", "ls"))}
    )

    event = parse_claude(lead_call, TOOLS, disk)

    assert isinstance(event, BeforeTool)
    assert event.history == ("ls",)


def test_a_call_other_than_shell_carries_no_history() -> None:
    disk = transcripts({MAIN_TRANSCRIPT: WORKER_SO_FAR})

    event = parse_claude(SPAWN, TOOLS, disk)

    assert isinstance(event, BeforeTool)
    assert event.history == ()


def test_a_tool_result_carries_the_newest_context_and_the_last_that_ran_a_tool() -> (
    None
):
    so_far = [
        *WORKER_SO_FAR,
        tool_result("toolu_09"),
        *model_call("m4", 90_000),
        *model_call("m5", 155_000, read("toolu_10"), bash("toolu_11", "ls")),
    ]
    disk = transcripts({WORKER_TRANSCRIPT: so_far})

    event = parse_claude(RAN, TOOLS, disk)

    assert isinstance(event, AfterTool)
    assert event.context == ContextSize(155_000, 70_000)


def test_the_first_call_has_no_previous_context() -> None:
    disk = transcripts({WORKER_TRANSCRIPT: model_call("m1", 20_000, bash("t1", "ls"))})

    event = parse_claude(RAN, TOOLS, disk)

    assert isinstance(event, AfterTool)
    assert event.context == ContextSize(20_000, None)


NO_USAGE: JsonObject = {
    "input_tokens": 0,
    "cache_read_input_tokens": 0,
    "cache_creation_input_tokens": 0,
}


@pytest.mark.parametrize(
    ("lines", "context"),
    [
        pytest.param(
            [
                *model_call("a", 148_000, bash("t1", "ls")),
                *model_call("b", 150_000, bash("t2", "ls"), read("t3")),
            ],
            ContextSize(150_000, 148_000),
            id="a call of several lines counts once",
        ),
        pytest.param(
            [
                *model_call("a", 148_000, bash("t1", "ls")),
                *model_call("b", 150_000, bash("t2", "ls")),
                b'{"type": "assis',
            ],
            ContextSize(150_000, 148_000),
            id="a partial last line is skipped",
        ),
        pytest.param(
            [
                *model_call("a", 148_000, bash("t1", "ls")),
                *model_call("t", 150_000),
                *model_call("b", 151_000, bash("t2", "ls")),
            ],
            ContextSize(151_000, 148_000),
            id="a text-only reply is no previous call",
        ),
        pytest.param(
            [
                *model_call("a", 150_000, bash("t1", "ls")),
                assistant("c", NO_USAGE, bash("t2", "ls")),
                *model_call("b", 150_000, bash("t3", "ls")),
            ],
            ContextSize(150_000, 150_000),
            id="an empty synthetic call is skipped",
        ),
        pytest.param(
            [
                *model_call("a", 148_000, bash("t1", "ls")),
                *model_call("b", 150_000, THINKING, bash("t2", "ls")),
                *model_call("c", 151_000, bash("t3", "ls")),
            ],
            ContextSize(151_000, 150_000),
            id="a call's text line does not hide its tool call",
        ),
        pytest.param(
            [
                *model_call("a", 148_000, bash("t1", "ls")),
                assistant(
                    "b",
                    {"input_tokens": 2_000, "cache_read_input_tokens": 150_000},
                    bash("t2", "ls"),
                ),
            ],
            ContextSize(152_000, 148_000),
            id="a call missing a cache count sums the counts it reports",
        ),
    ],
)
def test_the_context_counts_model_calls_that_ran_a_tool(
    lines: list[JsonObject | bytes], context: ContextSize
) -> None:
    raw = [
        line if isinstance(line, bytes) else json.dumps(line).encode() for line in lines
    ]

    def disk(path: Path) -> list[bytes]:
        return raw if path == WORKER_TRANSCRIPT else []

    event = parse_claude(RAN, TOOLS, on_disk(disk))

    assert isinstance(event, AfterTool)
    assert event.context == context


def test_a_subagent_is_not_judged_on_the_leads_context() -> None:
    disk = transcripts({MAIN_TRANSCRIPT: model_call("m1", 150_000, bash("t1", "ls"))})

    event = parse_claude(RAN, TOOLS, disk)

    assert isinstance(event, AfterTool)
    assert event.context is None


@pytest.mark.parametrize(
    "payload",
    [
        pytest.param(RAN, id="unreadable transcript"),
        pytest.param(
            {k: v for k, v in RAN.items() if k != "transcript_path"},
            id="no transcript path",
        ),
    ],
)
def test_no_transcript_gives_no_context(payload: JsonObject) -> None:
    event = parse_claude(payload, TOOLS, NO_TRANSCRIPT)

    assert isinstance(event, AfterTool)
    assert event.context is None


def test_a_session_start_reads_its_source_transcript_and_model() -> None:
    assert parse_claude(SESSION_START, TOOLS, NO_TRANSCRIPT) == SessionStart(
        SessionId("abc123"),
        Path("/work/repo"),
        Root(None),
        Source.COMPACT,
        Harness("claude-code"),
        Path("/home/u/.claude/projects/p/abc123.jsonl"),
        Model(ModelId("claude-opus-5-5"), None),
    )


def test_a_cleared_session_starts_in_its_new_session() -> None:
    # /clear opens a new session id: Claude Code 2.1.332 in a live probe
    # (95f8b7e4 -> eb2dca49), its SessionStart shaped as the hooks docs give it.
    cleared = "eb2dca49-3cd2-4b80-83fb-e3c0be2da8e4"
    transcript = f"/home/u/.claude/projects/p/{cleared}.jsonl"
    payload = {
        **SESSION_START,
        "session_id": cleared,
        "transcript_path": transcript,
        "source": "clear",
    }

    assert parse_claude(payload, TOOLS, NO_TRANSCRIPT) == SessionStart(
        SessionId(cleared),
        Path("/work/repo"),
        Root(None),
        Source.CLEAR,
        Harness("claude-code"),
        Path(transcript),
        Model(ModelId("claude-opus-5-5"), None),
    )


def test_a_session_start_naming_no_model_has_none() -> None:
    payload = {k: v for k, v in SESSION_START.items() if k != "model"}

    event = parse_claude(payload, TOOLS, NO_TRANSCRIPT)

    assert isinstance(event, SessionStart)
    assert event.model is None


@pytest.mark.parametrize("payload", RECORDED_STARTS)
def test_a_recorded_subagent_start_is_that_subagent_starting(
    payload: JsonObject,
) -> None:
    assert parse_claude(payload, TOOLS, NO_TRANSCRIPT) == AgentStart(
        SessionId(cast("str", payload["session_id"])),
        Path(cast("str", payload["cwd"])),
        Agent(
            AgentId(cast("str", payload["agent_id"])),
            Role(cast("str", payload["agent_type"])),
        ),
        harness=HARNESS,
        transcript=parse_transcript(payload["transcript_path"]),
    )


# A worker's start and its stop, shaped as the recorded ones.
WORKER_START: JsonObject = {**COMMON, **WORKER, "hook_event_name": "SubagentStart"}
WORKER_STOP: JsonObject = {**COMMON, **WORKER, "hook_event_name": "SubagentStop"}
# Multi-line, as a real brief is.
SPAWN_PROMPT = "Fuel: Max\nSlice: s1\n\nBuild the parser."


def spawned_with(text: str) -> JsonObject:
    """Line 0 of a subagent's transcript, as Claude Code 2.1.332 writes it."""
    return {
        "parentUuid": None,
        "isSidechain": True,
        "agentId": "a1b2",
        "type": "user",
        "message": {"role": "user", "content": text},
        "timestamp": "2026-12-16T23:50:42.939Z",
    }


def prompt_of(payload: JsonObject, disk: Reads) -> str | None:
    match caller(parse_claude(payload, TOOLS, disk)):
        case Spawned(agent=Agent(prompt=read)):
            return read
        case other:
            raise AssertionError(f"not a subagent: {other!r}")


@pytest.mark.parametrize(
    "payload",
    [
        pytest.param(WORKER_START, id="start"),
        pytest.param(SHELL_CALL, id="tool call"),
        pytest.param(RAN, id="tool result"),
        pytest.param(WORKER_DENIED, id="blocked call"),
        pytest.param(HANDBACK, id="hand-back"),
        pytest.param(WORKER_STOP, id="stop"),
    ],
)
def test_every_subagent_event_carries_the_prompt_line_0_of_its_transcript_holds(
    payload: JsonObject,
) -> None:
    disk = transcripts(
        {WORKER_TRANSCRIPT: [spawned_with(SPAWN_PROMPT), *WORKER_SO_FAR]}
    )

    assert prompt_of(payload, disk) == SPAWN_PROMPT


@pytest.mark.parametrize(
    "line_0",
    [
        pytest.param(b'{"type": "user", "message": {"role": "us', id="still written"),
        pytest.param(b"not json", id="not json"),
        pytest.param(
            json.dumps(WORKER_SO_FAR[0]).encode(), id="a model call, no prompt"
        ),
        pytest.param(
            json.dumps(
                spawned_with("x") | {"message": {"content": [{"type": "text"}]}}
            ).encode(),
            id="content no text",
        ),
        pytest.param(b"\xff\xfe", id="not utf-8"),
    ],
)
def test_a_line_0_that_holds_no_prompt_gives_none(line_0: bytes) -> None:
    disk = on_disk(lambda path: [line_0] if path == WORKER_TRANSCRIPT else [])

    assert prompt_of(WORKER_START, disk) is None


def test_a_subagent_with_no_transcript_yet_has_no_prompt() -> None:
    assert prompt_of(WORKER_START, NO_TRANSCRIPT) is None


def test_a_subagent_reads_its_own_line_0_not_its_spawners() -> None:
    disk = transcripts({MAIN_TRANSCRIPT: [spawned_with(SPAWN_PROMPT)]})

    assert prompt_of(WORKER_START, disk) is None


@pytest.mark.parametrize("payload", RECORDED_EXPANSIONS)
def test_a_recorded_typed_skill_is_its_command_name(payload: JsonObject) -> None:
    assert parse_claude(payload, TOOLS, NO_TRANSCRIPT) == PromptExpansion(
        SessionId(cast("str", payload["session_id"])),
        Path(cast("str", payload["cwd"])),
        Root(None),
        SkillName(cast("str", payload["command_name"])),
        cast("str", payload["command_args"]),
        harness=HARNESS,
        transcript=parse_transcript(payload["transcript_path"]),
    )


def test_a_typed_command_passes_its_words_verbatim() -> None:
    typed = TYPED_SKILL | {"command_args": "fix  the build\nnow"}

    match parse_claude(typed, TOOLS, NO_TRANSCRIPT):
        case PromptExpansion(args=args):
            assert args == "fix  the build\nnow"
        case other:
            pytest.fail(f"not a prompt expansion: {other}")


def test_an_mcp_prompt_passes_no_words() -> None:
    prompt = TYPED_SKILL | {"expansion_type": "mcp_prompt", "command_args": "x"}

    match parse_claude(prompt, TOOLS, NO_TRANSCRIPT):
        case PromptExpansion(args=args):
            assert args is None
        case other:
            pytest.fail(f"not a prompt expansion: {other}")


@pytest.mark.parametrize("payload", RECORDED_STOPS)
def test_a_recorded_subagent_stop_is_that_subagent_stopping(
    payload: JsonObject,
) -> None:
    event = parse_claude(payload, TOOLS, NO_TRANSCRIPT)

    assert isinstance(event, AgentStop)
    assert event.caller == Spawned(
        Agent(
            AgentId(cast("str", payload["agent_id"])),
            Role(cast("str", payload["agent_type"])),
        )
    )


def test_a_background_agent_still_runs_at_its_own_recorded_stop() -> None:
    launch = next(
        payload
        for payload in recorded_all("PostToolUse")
        if payload["tool_name"] == "Agent"
        and (spawn := cast("JsonObject", payload["tool_input"]))["subagent_type"]
        == "probe-child"
        and spawn.get("run_in_background") is True
    )
    child = cast("dict[str, str]", launch["tool_response"])["agentId"]
    stop = next(payload for payload in RECORDED_STOPS if payload["agent_id"] == child)

    event = parse_claude(stop, TOOLS, NO_TRANSCRIPT)

    assert isinstance(event, AgentStop)
    assert event.running == (AgentId(child),)


@pytest.mark.parametrize("payload", RECORDED_LEAD_STOPS)
def test_a_recorded_stop_is_the_lead_stopping(payload: JsonObject) -> None:
    event = parse_claude(payload, TOOLS, NO_TRANSCRIPT)

    assert isinstance(event, AgentStop)
    assert event.caller == Root(None)


def test_the_leads_stop_has_no_agent_and_its_running_background_agents() -> None:
    assert parse_claude(LEAD_STOP, TOOLS, NO_TRANSCRIPT) == AgentStop(
        SessionId("abc123"),
        Path("/work/repo"),
        Root(None),
        (AgentId("b1"),),
        harness=HARNESS,
        transcript=MAIN_TRANSCRIPT,
    )


def test_a_stop_with_no_background_tasks_has_none_running() -> None:
    payload = {k: v for k, v in LEAD_STOP.items() if k != "background_tasks"}

    assert parse_claude(payload, TOOLS, NO_TRANSCRIPT) == AgentStop(
        SessionId("abc123"),
        Path("/work/repo"),
        Root(None),
        (),
        harness=HARNESS,
        transcript=MAIN_TRANSCRIPT,
    )


@pytest.mark.parametrize(
    "payload",
    [
        *RECORDED_STARTS,
        *RECORDED_EXPANSIONS,
        *RECORDED_STOPS,
        *RECORDED_LEAD_STOPS,
        SESSION_START,
        SPAWN,
        RAN,
        LEAD_DENIED,
        WORKER_DENIED,
        LEAD_STOP,
    ],
)
def test_an_event_the_adapter_reads_reaches_a_hook_unchanged(
    payload: JsonObject,
) -> None:
    event = parse_claude(payload, TOOLS, NO_TRANSCRIPT)

    assert parse_event(emit_event(event)) == event


def test_a_lead_tool_call_has_no_agent() -> None:
    assert parse_claude(SPAWN, TOOLS, NO_TRANSCRIPT) == BeforeTool(
        SessionId("abc123"),
        Path("/work/repo"),
        Root(None),
        Tool.DELEGATE,
        {
            "description": "Implement slice 1",
            "prompt": "Fuel: Max",
            "subagent_type": "implementer",
        },
        harness=HARNESS,
        transcript=MAIN_TRANSCRIPT,
        call=CallId("toolu_01"),
    )


def test_a_subagent_is_its_id_and_its_type_as_role() -> None:
    event = parse_claude(HANDBACK, TOOLS, NO_TRANSCRIPT)

    assert event == BeforeTool(
        SessionId("abc123"),
        Path("/work/repo"),
        Spawned(Agent(AgentId("a1b2"), Role("implementer"))),
        Tool.HANDBACK,
        {"message": "READY commit abc"},
        harness=HARNESS,
        transcript=MAIN_TRANSCRIPT,
        call=CallId("toolu_02"),
    )


def test_a_tool_result_carries_its_output() -> None:
    match parse_claude(RAN, TOOLS, NO_TRANSCRIPT):
        case AfterTool(tool=Tool.SHELL, output={"stdout": str(stdout)}):
            assert stdout.endswith("/pull/7\n")
        case event:
            raise AssertionError(event)


@pytest.mark.parametrize("name", ["WebFetch", "WebSearch"])
def test_a_vendor_free_name_covers_each_of_its_claude_tools(name: str) -> None:
    event = parse_claude(
        SPAWN | {"tool_name": name, "tool_input": {}}, TOOLS, NO_TRANSCRIPT
    )

    assert isinstance(event, BeforeTool)
    assert event.tool == Tool.WEB


def test_a_tool_with_no_vendor_free_name_is_other() -> None:
    event = parse_claude(
        RAN | {"tool_name": "mcp__github__get_pr", "tool_input": {}},
        TOOLS,
        NO_TRANSCRIPT,
    )

    assert isinstance(event, AfterTool)
    assert event.tool == Tool.OTHER


@pytest.mark.parametrize(
    "payload",
    [
        pytest.param(HANDBACK | {"agent_type": None}, id="null type"),
        pytest.param(
            {k: v for k, v in HANDBACK.items() if k != "agent_type"}, id="no type"
        ),
    ],
)
def test_a_subagent_with_no_type_has_no_role(payload: JsonObject) -> None:
    event = parse_claude(payload, TOOLS, NO_TRANSCRIPT)

    assert caller(event) == Spawned(Agent(AgentId("a1b2"), None))


def test_a_subagent_claude_names_no_id_is_a_subagent_with_no_id() -> None:
    event = parse_claude(HANDBACK | {"agent_id": None}, TOOLS, NO_TRANSCRIPT)

    assert caller(event) == Spawned(Agent(None, None))


def every_path_holds(lines: list[JsonObject]) -> Reads:
    """A fake disk where any path reads as `lines`."""
    return on_disk(lambda _: [json.dumps(line).encode() for line in lines])


def test_a_subagent_with_no_id_carries_no_history() -> None:
    disk = every_path_holds(WORKER_SO_FAR)

    event = parse_claude(SHELL_CALL | {"agent_id": None}, TOOLS, disk)

    assert isinstance(event, BeforeTool)
    assert event.history == ()


def test_a_subagent_with_no_id_carries_no_context() -> None:
    disk = every_path_holds(WORKER_SO_FAR)

    event = parse_claude(RAN | {"agent_id": None}, TOOLS, disk)

    assert isinstance(event, AfterTool)
    assert event.context is None


@pytest.mark.parametrize(
    "payload",
    [
        pytest.param(SESSION_START, id="session start"),
        pytest.param(SPAWN, id="tool call"),
        pytest.param(LEAD_RAN, id="tool result"),
        pytest.param(TYPED_SKILL, id="typed skill"),
        pytest.param(LEAD_STOP, id="stop"),
    ],
)
def test_a_lead_started_as_an_agent_type_is_still_the_lead_of_that_role(
    payload: JsonObject,
) -> None:
    event = parse_claude(payload | {"agent_type": "review-lead"}, TOOLS, NO_TRANSCRIPT)

    assert caller(event) == Root(Role("review-lead"))
    assert json.loads(emit_event(event))["lead_role"] == "review-lead"


def test_a_lead_started_as_no_agent_type_names_no_role() -> None:
    event = parse_claude(SPAWN, TOOLS, NO_TRANSCRIPT)

    assert json.loads(emit_event(event))["lead_role"] is None


def test_a_subagents_type_is_its_own_role_not_a_lead_role() -> None:
    event = parse_claude(HANDBACK, TOOLS, NO_TRANSCRIPT)

    assert json.loads(emit_event(event))["lead_role"] is None


@pytest.mark.parametrize(
    ("payload", "error"),
    [
        pytest.param(SESSION_START | {"source": "fork"}, "fork", id="unknown source"),
        pytest.param(
            SESSION_START | {"transcript_path": "p/abc123.jsonl"},
            "not an absolute normalised transcript path",
            id="relative transcript path",
        ),
        pytest.param(
            COMMON | {"hook_event_name": "Notification"},
            "not a SessionStart",
            id="unknown event",
        ),
        pytest.param(
            LEAD_STOP | {"background_tasks": "b1"},
            "background_tasks 'b1' is not a list",
            id="background tasks not a list",
        ),
        pytest.param(
            SPAWN | {"agent_id": "a1", "agent_type": 7},
            "agent_type 7 is not a string",
            id="agent type not a string",
        ),
        pytest.param(
            SPAWN | {"agent_type": 7},
            "agent_type 7 is not a string",
            id="lead's agent type not a string",
        ),
        pytest.param(
            SPAWN | {"agent_id": 7, "agent_type": "implementer"},
            "agent_id 7 is not a string",
            id="agent id not a string",
        ),
        pytest.param(
            {k: v for k, v in SUBAGENT_START.items() if k != "agent_id"},
            "names no agent_id",
            id="subagent start with no agent",
        ),
        pytest.param(
            {k: v for k, v in TYPED_SKILL.items() if k != "command_name"},
            "not a SessionStart",
            id="typed skill with no name",
        ),
    ],
)
def test_a_payload_outside_the_contract_is_an_error(payload: Json, error: str) -> None:
    with pytest.raises(ValueError, match=error):
        _ = parse_claude(payload, TOOLS, NO_TRANSCRIPT)


# ---- Tool call ids, token usage and the session's export ---------------------------


def call_of(payload: JsonObject) -> CallId | None:
    match parse_claude(payload, TOOLS, NO_TRANSCRIPT):
        case BeforeTool(call=call) | AfterTool(call=call):
            return call
        case other:
            pytest.fail(f"no tool event: {other!r}")


def test_a_recorded_spawn_and_its_result_name_the_same_call() -> None:
    spawns = [
        call_of(payload)
        for payload in recorded_all("PreToolUse")
        if payload["tool_name"] == "Agent"
    ]
    results = [
        call_of(payload)
        for payload in recorded_all("PostToolUse")
        if payload["tool_name"] == "Agent"
    ]

    assert None not in spawns
    assert len(set(spawns)) == len(spawns)
    assert set(results) == set(spawns)


def test_a_call_claude_names_no_id_has_none() -> None:
    payload = {k: v for k, v in SPAWN.items() if k != "tool_use_id"}

    assert call_of(payload) is None


def every_count(fresh: int, read: int, written: int, output: int) -> JsonObject:
    return {
        "input_tokens": fresh,
        "cache_read_input_tokens": read,
        "cache_creation_input_tokens": written,
        "output_tokens": output,
    }


def peak_of(lines: list[JsonObject]) -> int | None:
    match parse_claude(
        SESSION_END, TOOLS, transcripts({SESSION_END_TRANSCRIPT: lines})
    ):
        case SessionEnded(context_peak=peak):
            return peak
        case other:
            pytest.fail(f"not a session end: {other!r}")


def test_a_request_written_over_several_lines_counts_once_toward_the_peak() -> None:
    lines = [
        assistant("m1", every_count(1, 2, 3, output=5), THINKING),
        assistant("m1", every_count(10, 2, 3, output=40), bash("t1", "ls")),
        assistant("m2", every_count(1, 2, 3, output=7), THINKING),
    ]

    assert peak_of(lines) == 15


def test_a_request_that_does_not_report_every_input_count_sets_no_peak() -> None:
    lines = [
        assistant("m1", every_count(1, 2, 3, output=5), THINKING),
        assistant(
            "m2",
            {
                "input_tokens": 10,
                "cache_creation_input_tokens": 30,
                "output_tokens": 7,
            },
            THINKING,
        ),
    ]

    assert peak_of(lines) == 6


@given(
    st.dictionaries(
        st.text(min_size=1, max_size=4),
        st.tuples(
            st.integers(min_value=0, max_value=10**9),
            st.integers(min_value=1, max_value=3),
        ),
        min_size=1,
        max_size=6,
    ),
    st.randoms(use_true_random=False),
)
def test_the_peak_is_the_largest_request_whatever_its_repeats_and_order(
    requests: dict[str, tuple[int, int]], order: Random
) -> None:
    lines = [
        line
        for message_id, (tokens, repeats) in requests.items()
        for _ in range(repeats)
        for line in model_call(message_id, tokens + 13)
    ]
    order.shuffle(lines)

    assert peak_of(lines) == max(tokens + 13 for tokens, _ in requests.values())


def test_a_lead_whose_transcript_cannot_be_read_has_no_peak() -> None:
    match parse_claude(SESSION_END, TOOLS, NO_TRANSCRIPT):
        case SessionEnded(context_peak=peak):
            assert peak is None
        case other:
            pytest.fail(f"not a session end: {other!r}")


SUBAGENT_STOP: JsonObject = {
    **COMMON,
    **WORKER,
    "hook_event_name": "SubagentStop",
    "stop_hook_active": False,
    "agent_transcript_path": str(WORKER_TRANSCRIPT),
}


def requests_of(payload: JsonObject, disk: Reads) -> tuple[Request, ...]:
    match parse_claude(payload, TOOLS, disk):
        case AgentStop(requests=requests):
            return requests
        case other:
            pytest.fail(f"no stop: {other!r}")


# REQUESTS_TURN's requests as Claude counted them, each by its last line.
LOGGED_REQUESTS = (
    Request(
        RequestId("req_01"),
        datetime(2026, 12, 16, 15, 3, 55, 84_000, UTC),
        ModelId("claude-opus-5-5"),
        ByHook(Effort("medium")),
        input=2,
        cache_read=13_863,
        cache_write=34_033,
        output=173,
        cache_write_5m=0,
        cache_write_1h=34_033,
        reasoning=20,
    ),
    Request(
        RequestId("req_02"),
        datetime(2026, 12, 16, 15, 3, 56, 719_000, UTC),
        ModelId("claude-opus-5-5"),
        ByHook(Effort("medium")),
        input=2,
        cache_read=47_896,
        cache_write=418,
        output=79,
        cache_write_5m=18,
        cache_write_1h=400,
        reasoning=0,
    ),
)


def test_a_subagents_stop_carries_each_request_once_as_claude_counted_it() -> None:
    disk = transcripts({WORKER_TRANSCRIPT: REQUESTS_TURN})

    assert requests_of(SUBAGENT_STOP, disk) == LOGGED_REQUESTS


def test_the_leads_stop_carries_its_requests() -> None:
    disk = transcripts({MAIN_TRANSCRIPT: REQUESTS_TURN})

    assert requests_of(LEAD_STOP, disk) == LOGGED_REQUESTS


def test_a_request_logged_with_no_time_or_model_is_left_out() -> None:
    disk = transcripts({WORKER_TRANSCRIPT: model_call("m1", 1_000)})

    assert requests_of(SUBAGENT_STOP, disk) == ()


def test_a_request_lacking_a_count_is_left_out_and_the_rest_kept() -> None:
    lacking = logged_call(
        "req_04",
        "2026-12-16T15:03:56.000Z",
        without_key(every_count(1, 2, 3, 4), "output_tokens"),
        THINKING,
    )
    turn = [*REQUESTS_TURN[:3], lacking, *REQUESTS_TURN[3:]]
    disk = transcripts({WORKER_TRANSCRIPT: turn})

    assert requests_of(SUBAGENT_STOP, disk) == LOGGED_REQUESTS


ONE_CALL = logged_call(
    "m1", "2026-12-16T15:00:00.000Z", every_count(1, 2, 3, 4), THINKING
)


def test_a_request_with_no_split_or_thinking_leaves_them_unknown() -> None:
    disk = transcripts({WORKER_TRANSCRIPT: [ONE_CALL]})

    (request,) = requests_of(SUBAGENT_STOP, disk)

    assert (request.cache_write_5m, request.cache_write_1h, request.reasoning) == (
        None,
        None,
        None,
    )


def test_a_line_with_no_effort_names_none() -> None:
    disk = transcripts({WORKER_TRANSCRIPT: [without_key(ONE_CALL, "effort")]})

    (request,) = requests_of(SUBAGENT_STOP, disk)

    assert request.source == ByHook(None)


@given(
    st.dictionaries(
        st.text(min_size=1, max_size=4),
        st.tuples(
            st.tuples(*[st.integers(min_value=0, max_value=10**6)] * 4),
            st.integers(min_value=1, max_value=3),
        ),
        min_size=1,
        max_size=6,
    ),
    st.randoms(use_true_random=False),
)
def test_a_stop_carries_each_request_once_whatever_its_repeats_and_order(
    calls: dict[str, tuple[tuple[int, int, int, int], int]], order: Random
) -> None:
    lines = [
        logged_call(
            request_id,
            "2026-12-16T15:00:00.000Z",
            every_count(fresh, read, written, output=output),
            THINKING,
        )
        for request_id, ((fresh, read, written, output), repeats) in calls.items()
        for _ in range(repeats)
    ]
    order.shuffle(lines)
    disk = transcripts({WORKER_TRANSCRIPT: lines})

    requests = requests_of(SUBAGENT_STOP, disk)

    assert sorted(request.id for request in requests) == sorted(calls)


def answered(model: str, lines: list[JsonObject]) -> list[JsonObject]:
    """These lines, each naming `model` as the one that answered."""
    return [answered_line(model, line) for line in lines]


def answered_line(model: str, line: JsonObject) -> JsonObject:
    message: JsonObject = cast("JsonObject", line["message"]) | {"model": model}
    return {**line, "message": message}


def response_model_of(payload: JsonObject, disk: Reads) -> ModelId | None:
    match parse_claude(payload, TOOLS, disk):
        case BeforeTool(response_model=model) | AgentStop(response_model=model):
            return model
        case other:
            pytest.fail(f"no event with a response model: {other!r}")


def test_a_hand_back_and_a_stop_name_the_last_model_that_answered() -> None:
    disk = transcripts(
        {
            WORKER_TRANSCRIPT: answered("claude-opus-4-5", model_call("m1", 1_000))
            + answered("claude-haiku-4-5", model_call("m2", 2_000)),
            MAIN_TRANSCRIPT: answered("claude-opus-4-5", model_call("l1", 9_000)),
        }
    )

    assert response_model_of(HANDBACK, disk) == ModelId("claude-haiku-4-5")
    assert response_model_of(SUBAGENT_STOP, disk) == ModelId("claude-haiku-4-5")
    assert response_model_of(LEAD_STOP, disk) is None
    assert response_model_of(SHELL_CALL, disk) is None


def test_a_line_claude_wrote_itself_names_no_model_that_answered() -> None:
    disk = transcripts(
        {
            WORKER_TRANSCRIPT: answered("claude-opus-4-5", model_call("m1", 1_000))
            + answered("<synthetic>", model_call("m2", 2_000))
        }
    )

    assert response_model_of(SUBAGENT_STOP, disk) == ModelId("claude-opus-4-5")


def test_a_transcript_naming_no_model_or_unread_names_none() -> None:
    assert (
        response_model_of(
            SUBAGENT_STOP, transcripts({WORKER_TRANSCRIPT: model_call("m1", 1_000)})
        )
        is None
    )
    assert response_model_of(SUBAGENT_STOP, NO_TRANSCRIPT) is None


def test_a_real_transcript_names_the_model_that_answered() -> None:
    lead = next(
        text
        for path, text in recorded_transcripts().items()
        if "/subagents/" not in path
    )
    lines = [
        line
        for raw in lead.encode().splitlines()
        if (line := parse_model_line(raw)) is not None
    ]

    assert answering_model(lines) == ModelId("claude-haiku-5-5")


# A subagent that ended on text, as Claude Code 2.1.332 stops it: the field
# holds that text. Claude then re-prompts it to hand back and stops it again,
# with no field.
CLOSING = "The `true` command ran twice and exited with no output, as expected."
CLOSING_STOP: JsonObject = {
    **SUBAGENT_STOP,
    "effort": {"level": "medium"},
    "background_tasks": [],
    "session_crons": [],
    "last_assistant_message": CLOSING,
}


def final_message_of(payload: JsonObject, disk: Reads) -> str | None:
    match parse_claude(payload, TOOLS, disk):
        case AgentStop(final_message=final_message):
            return final_message
        case other:
            pytest.fail(f"no stop: {other!r}")


def test_a_stop_carries_the_closing_message_claude_names() -> None:
    disk = transcripts({WORKER_TRANSCRIPT: model_call("m1", 1_000)})

    assert final_message_of(CLOSING_STOP, disk) == CLOSING
    assert final_message_of(
        LEAD_STOP | {"last_assistant_message": "finished"}, disk
    ) == ("finished")


def test_a_stop_claude_names_no_message_reads_the_last_text_of_its_own_transcript() -> (
    None
):
    disk = transcripts(
        {
            WORKER_TRANSCRIPT: model_call(
                "m1", 1_000, {"type": "text", "text": "Done."}
            )
            + model_call(
                "m2", 1_100, bash("toolu_09", "true"), {"type": "text", "text": " "}
            ),
            MAIN_TRANSCRIPT: model_call("l1", 9_000, {"type": "text", "text": "lead"}),
        }
    )

    assert final_message_of(SUBAGENT_STOP, disk) == "Done."
    assert (
        final_message_of(CLOSING_STOP | {"last_assistant_message": ""}, disk) == "Done."
    )
    assert final_message_of(LEAD_STOP, disk) == "lead"


def test_a_stop_with_no_closing_text_anywhere_has_none() -> None:
    disk = transcripts(
        {WORKER_TRANSCRIPT: model_call("m1", 1_000, bash("toolu_09", "true"))}
    )

    assert final_message_of(SUBAGENT_STOP, disk) is None
    assert final_message_of(SUBAGENT_STOP, NO_TRANSCRIPT) is None


def test_a_closing_message_that_is_no_string_is_refused() -> None:
    with pytest.raises(ValueError, match="last_assistant_message"):
        _ = parse_claude(
            CLOSING_STOP | {"last_assistant_message": 7}, TOOLS, NO_TRANSCRIPT
        )


@given(st.text().filter(str.strip))
def test_the_closing_message_claude_names_reaches_the_wire_verbatim(said: str) -> None:
    disk = transcripts({WORKER_TRANSCRIPT: model_call("m1", 1_000)})
    event = parse_claude(CLOSING_STOP | {"last_assistant_message": said}, TOOLS, disk)

    assert json.loads(emit_event(event))["final_message"] == said


@pytest.mark.parametrize(
    "payload",
    [
        pytest.param(HANDBACK, id="a hand-back"),
        pytest.param(SUBAGENT_STOP, id="a subagent's stop"),
        pytest.param(LEAD_STOP, id="the lead's stop"),
        pytest.param(SHELL_CALL, id="a shell call"),
    ],
)
def test_no_event_carries_a_summed_usage(payload: JsonObject) -> None:
    disk = transcripts(
        {WORKER_TRANSCRIPT: WORKER_SO_FAR, MAIN_TRANSCRIPT: WORKER_SO_FAR}
    )

    assert "usage" not in json.loads(emit_event(parse_claude(payload, TOOLS, disk)))


@pytest.mark.parametrize("session", ["abc123", "a b", "it's", "$HOME `ls`", "a\nb"])
def test_a_shell_sourcing_the_setup_hands_its_commands_the_session(
    session: str,
) -> None:
    # printenv runs as a child, so it sees the session only if it is exported.
    script = shell_setup(SessionId(session)) + "printenv STATE_SESSION"

    done = subprocess.run(
        ["bash", "-c", script], capture_output=True, text=True, check=True
    )

    assert done.stdout == session + "\n"


def test_a_command_reading_stdin_after_the_setup_ends_at_once(tmp_path: Path) -> None:
    env_file = tmp_path / "env.sh"
    _ = env_file.write_text(shell_setup(SessionId("abc123")))
    # Claude's stdin for a command that holds `<`: open, and never written to.
    silent, stdin = socket.socketpair()

    with silent, stdin:
        done = subprocess.run(
            ["bash", "-c", '. "$1" && cat', "bash", str(env_file)],
            stdin=stdin.fileno(),
            capture_output=True,
            text=True,
            timeout=10,
            check=True,
        )

    assert done.stdout == ""


START_EVENT = parse_claude(SESSION_START, TOOLS, NO_TRANSCRIPT)
RAN_EVENT = parse_claude(RAN, TOOLS, NO_TRANSCRIPT)
SUBAGENT_START_EVENT = parse_claude(SUBAGENT_START, TOOLS, NO_TRANSCRIPT)
TYPED_SKILL_EVENT = parse_claude(TYPED_SKILL, TOOLS, NO_TRANSCRIPT)


@pytest.mark.parametrize(
    ("event", "note", "output"),
    [
        pytest.param(START_EVENT, Note(), {}, id="nothing to say"),
        pytest.param(
            START_EVENT,
            Note("resume here"),
            {
                "hookSpecificOutput": {
                    "hookEventName": "SessionStart",
                    "additionalContext": "resume here",
                }
            },
            id="context at start",
        ),
        pytest.param(
            RAN_EVENT,
            Note("recorded"),
            {
                "hookSpecificOutput": {
                    "hookEventName": "PostToolUse",
                    "additionalContext": "recorded",
                }
            },
            id="context after a tool",
        ),
        pytest.param(
            SUBAGENT_START_EVENT,
            Note("brief"),
            {
                "hookSpecificOutput": {
                    "hookEventName": "SubagentStart",
                    "additionalContext": "brief",
                }
            },
            id="context at a subagent's start",
        ),
        pytest.param(
            TYPED_SKILL_EVENT,
            Note("begin"),
            {
                "hookSpecificOutput": {
                    "hookEventName": "UserPromptExpansion",
                    "additionalContext": "begin",
                }
            },
            id="context beside a typed skill",
        ),
        pytest.param(SUBAGENT_START_EVENT, Note(), {}, id="nothing at a start"),
        pytest.param(
            parse_claude(RECORDED_STOPS[0], TOOLS, NO_TRANSCRIPT),
            Note("go on"),
            {},
            id="no context at a subagent's stop",
        ),
        pytest.param(
            parse_claude(LEAD_STOP, TOOLS, NO_TRANSCRIPT),
            Note("go on"),
            {},
            id="no context at the lead's stop",
        ),
        pytest.param(
            parse_claude(SUBAGENT_FAILED, TOOLS, NO_TRANSCRIPT),
            Note("go on"),
            {},
            id="no context at a failed request",
        ),
        pytest.param(
            parse_claude(SESSION_END, TOOLS, NO_TRANSCRIPT),
            Note("bye"),
            {},
            id="no context at a session's end",
        ),
    ],
)
def test_a_note_becomes_claudes_output(
    event: Observed, note: Note, output: JsonObject
) -> None:
    assert note_to_claude(event, note) == output


@pytest.mark.parametrize(
    ("verdict", "output"),
    [
        pytest.param(Allow(), {}, id="nothing to say"),
        pytest.param(
            Allow("advice", {"prompt": "Fuel: Max\nDiff: /tmp/d"}),
            {
                "hookSpecificOutput": {
                    "hookEventName": "PreToolUse",
                    "updatedInput": {"prompt": "Fuel: Max\nDiff: /tmp/d"},
                    "additionalContext": "advice",
                }
            },
            id="a rewrite sets no permission decision",
        ),
        pytest.param(
            Deny("not now", "why"),
            {
                "hookSpecificOutput": {
                    "hookEventName": "PreToolUse",
                    "permissionDecision": "deny",
                    "permissionDecisionReason": "not now",
                    "additionalContext": "why",
                }
            },
            id="deny",
        ),
    ],
)
def test_a_verdict_becomes_claudes_output(verdict: Verdict, output: JsonObject) -> None:
    assert verdict_to_claude(verdict) == output


# End to end: the built adapter, its deployed tool table, real hooks.

PREPEND = """
import json, sys
event = json.load(sys.stdin)
prompt = event["input"]["prompt"]
print(json.dumps({"context": event["agent"] is None and "lead spawns" or "worker", "updatedInput": dict(event["input"], prompt=prompt + "\\nDiff: /tmp/d")}))
"""


def adapter(
    tmp_path: Path,
    manifest: JsonObject,
    payload: JsonObject,
    env: dict[str, str] | None = None,
) -> subprocess.CompletedProcess[str]:
    manifest_file = tmp_path / "manifest.json"
    _ = manifest_file.write_text(json.dumps(manifest))
    return subprocess.run(
        [ADAPTER, TOOLS_FILE, str(manifest_file)],
        input=json.dumps(payload),
        capture_output=True,
        text=True,
        check=False,
        # Claude's own CLAUDE_PROJECT_DIR, when the tests run under it, stays
        # out, and the tool-call log goes to the test's own state home.
        env={k: v for k, v in os.environ.items() if k != "CLAUDE_PROJECT_DIR"}
        | {"XDG_STATE_HOME": str(tmp_path / "state")}
        | (env or {}),
    )


def tool_call_lines(tmp_path: Path) -> list[JsonObject]:
    """The lines of the one day file the adapter logged under `adapter`'s
    state home, read by glob so no test names a date."""
    days = list((tmp_path / "state" / "agents" / "tool-calls").glob("*.jsonl"))
    assert len(days) == 1, days
    return [
        cast("JsonObject", json.loads(line))
        for line in days[0].read_text().splitlines()
    ]


def test_the_built_adapter_runs_an_events_hooks_and_answers_claude(
    tmp_path: Path,
) -> None:
    manifest: JsonObject = {
        "beforeTool": [
            declared("broken", None, "raise SystemExit(2)"),
            declared("diff", ["delegate"], PREPEND),
            declared(
                "shell-only",
                ["shell"],
                'print(\'{"decision": "deny", "reason": "no"}\')',
            ),
        ],
    }

    done = adapter(tmp_path, manifest, SPAWN)

    assert done.returncode == 0, done.stderr
    assert json.loads(done.stdout) == {
        "hookSpecificOutput": {
            "hookEventName": "PreToolUse",
            "updatedInput": {
                "description": "Implement slice 1",
                "prompt": "Fuel: Max\nDiff: /tmp/d",
                "subagent_type": "implementer",
            },
            "additionalContext": "hook broken: exit 2: \n\nlead spawns",
        }
    }


def test_the_built_adapter_tells_a_deny_after_the_tool_ran_and_never_denies(
    tmp_path: Path,
) -> None:
    manifest: JsonObject = {
        "afterTool": [
            declared("late", None, 'print(\'{"decision": "deny", "reason": "no"}\')')
        ]
    }

    done = adapter(tmp_path, manifest, RAN)

    assert done.returncode == 0, done.stderr
    told = "hook late: bad output: only beforeTool may set ['decision', 'reason']"
    assert json.loads(done.stdout) == {
        "hookSpecificOutput": {
            "hookEventName": "PostToolUse",
            "additionalContext": told,
        }
    }


DEPLOYED_TOOLS = [
    (name, claude_tool)
    for name, claude_tools in cast(
        "dict[str, list[str]]", json.loads(Path(TOOLS_FILE).read_text())
    ).items()
    for claude_tool in claude_tools
]


@pytest.mark.parametrize(("name", "claude_tool"), DEPLOYED_TOOLS)
def test_the_built_adapter_knows_every_tool_the_table_deploys(
    tmp_path: Path, name: str, claude_tool: str
) -> None:
    manifest: JsonObject = {
        "afterTool": [
            declared(
                "seen",
                None,
                "import json, sys; print(json.dumps({'context': json.load(sys.stdin)['tool']}))",
            )
        ]
    }

    done = adapter(tmp_path, manifest, RAN | {"tool_name": claude_tool})

    assert json.loads(done.stdout)["hookSpecificOutput"]["additionalContext"] == name


def test_the_built_adapter_refuses_what_it_cannot_read_and_lets_claude_go_on(
    tmp_path: Path,
) -> None:
    done = adapter(tmp_path, {}, COMMON | {"hook_event_name": "Notification"})

    assert done.returncode == 1
    assert done.stderr.startswith("agent-hook-claude: not a SessionStart")
    assert done.stdout == ""


ECHO = "import json, sys; e = json.load(sys.stdin); print(json.dumps({'context': json.dumps(e[sys.argv[1]])}))"


def echoed(done: subprocess.CompletedProcess[str]) -> Json:
    """The JSON a hook gave as its context, such as the field `echo` saw."""
    assert done.returncode == 0, done.stderr
    output = cast("dict[str, dict[str, str]]", json.loads(done.stdout))
    return cast("Json", json.loads(output["hookSpecificOutput"]["additionalContext"]))


def echo(field: str) -> JsonObject:
    return {
        "name": "echo",
        "tools": None,
        "command": [sys.executable, "-c", ECHO, field],
    }


def at(tmp_path: Path, payload: JsonObject) -> JsonObject:
    return payload | {"transcript_path": str(tmp_path / "abc123.jsonl")}


def test_the_built_adapter_hands_a_subagents_hook_its_recent_shell_commands(
    tmp_path: Path,
) -> None:
    worker_transcript = tmp_path / "abc123" / "subagents" / "agent-a1b2.jsonl"
    write_transcript(worker_transcript, WORKER_SO_FAR, filler=TAIL_BYTES)

    done = adapter(
        tmp_path, {"beforeTool": [echo("history")]}, at(tmp_path, SHELL_CALL)
    )

    assert echoed(done) == ["git status", "gh pr checks 7"]


def test_the_built_adapter_appends_the_shell_setup_to_claudes_env_file(
    tmp_path: Path,
) -> None:
    env_file = tmp_path / "env.sh"
    _ = env_file.write_text("export A=1\n")

    done = adapter(tmp_path, {}, SESSION_START, {"CLAUDE_ENV_FILE": str(env_file)})

    assert done.returncode == 0, done.stderr
    assert env_file.read_text() == (
        "export A=1\nexport STATE_SESSION=abc123\nexec </dev/null\n"
    )


def test_the_built_adapter_names_claudes_project_dir_as_the_launch_dir(
    tmp_path: Path,
) -> None:
    # The shell has moved on to a subdirectory: the launch dir stays put.
    moved = SHELL_CALL | {"cwd": "/work/repo/sub"}

    done = adapter(
        tmp_path,
        {"beforeTool": [echo("launch_dir")]},
        moved,
        {"CLAUDE_PROJECT_DIR": "/work/repo"},
    )

    assert echoed(done) == "/work/repo"


@pytest.mark.parametrize("project_dir", [None, ""])
def test_no_project_dir_names_no_launch_dir(project_dir: str | None) -> None:
    event = parse_claude(SHELL_CALL, TOOLS, NO_TRANSCRIPT)

    assert launched_in(event, project_dir).launch_dir is None


def test_a_project_dir_is_normalised_as_the_contract_takes_it() -> None:
    event = parse_claude(SHELL_CALL, TOOLS, NO_TRANSCRIPT)

    assert launched_in(event, "/work//repo/./").launch_dir == Path("/work/repo")


def test_the_built_adapter_hands_a_hook_the_context_after_any_tool(
    tmp_path: Path,
) -> None:
    write_transcript(
        tmp_path / "abc123" / "subagents" / "agent-a1b2.jsonl", WORKER_SO_FAR
    )
    mcp_ran = RAN | {"tool_name": "mcp__github__get_pr", "tool_input": {}}

    done = adapter(tmp_path, {"afterTool": [echo("context")]}, at(tmp_path, mcp_ran))

    assert echoed(done) == {"tokens": 70_000, "previous": 60_000}


def test_the_built_adapter_runs_the_hooks_without_a_transcript(tmp_path: Path) -> None:
    done = adapter(tmp_path, {"afterTool": [echo("context")]}, at(tmp_path, RAN))

    assert echoed(done) is None


def test_the_built_adapter_hands_a_starting_subagents_hook_its_agent(
    tmp_path: Path,
) -> None:
    done = adapter(tmp_path, {"agentStart": [echo("agent")]}, SUBAGENT_START)

    assert echoed(done) == {
        "id": SUBAGENT_START["agent_id"],
        "role": SUBAGENT_START["agent_type"],
        "prompt": None,
    }


def test_the_built_adapter_hands_a_starting_subagents_hook_its_prompt(
    tmp_path: Path,
) -> None:
    write_transcript(
        tmp_path / "abc123" / "subagents" / "agent-a1b2.jsonl",
        [spawned_with(SPAWN_PROMPT), *WORKER_SO_FAR],
    )

    done = adapter(
        tmp_path, {"agentStart": [echo("agent")]}, at(tmp_path, WORKER_START)
    )

    assert echoed(done) == {"id": "a1b2", "role": "implementer", "prompt": SPAWN_PROMPT}


def test_the_built_adapter_hands_a_long_running_subagents_hook_its_prompt(
    tmp_path: Path,
) -> None:
    # Line 0 lies before the last TAIL_BYTES: only a read of the head finds it.
    write_transcript(
        tmp_path / "abc123" / "subagents" / "agent-a1b2.jsonl",
        WORKER_SO_FAR,
        filler=TAIL_BYTES,
        head=[spawned_with(SPAWN_PROMPT)],
    )

    done = adapter(tmp_path, {"beforeTool": [echo("agent")]}, at(tmp_path, SHELL_CALL))

    assert echoed(done) == {"id": "a1b2", "role": "implementer", "prompt": SPAWN_PROMPT}


def test_the_built_adapter_hands_a_long_running_subagents_stop_its_every_request(
    tmp_path: Path,
) -> None:
    # The requests lie before the last TAIL_BYTES: only a whole read finds them.
    write_transcript(
        tmp_path / "abc123" / "subagents" / "agent-a1b2.jsonl",
        WORKER_SO_FAR,
        filler=TAIL_BYTES,
        head=[spawned_with(SPAWN_PROMPT), *REQUESTS_TURN],
    )

    seen = tmp_path / "seen.json"

    done = adapter(
        tmp_path, {"agentStop": [recording(seen)]}, at(tmp_path, WORKER_STOP)
    )

    assert done.returncode == 0, done.stderr
    event = cast("dict[str, list[dict[str, Json]]]", json.loads(seen.read_text()))
    assert [request["request_id"] for request in event["requests"]] == [
        request.id for request in LOGGED_REQUESTS
    ]


def test_the_built_adapter_hands_a_typed_skills_hook_its_name(
    tmp_path: Path,
) -> None:
    done = adapter(tmp_path, {"promptExpansion": [echo("skill")]}, TYPED_SKILL)

    assert echoed(done) == TYPED_SKILL["command_name"]


def recording(seen: Path) -> JsonObject:
    """A hook that writes the event it reads to `seen` and asks to go on."""
    record = RECORD + '; print(\'{"context": "go on"}\')'
    return {
        "name": "ended",
        "tools": None,
        "command": [sys.executable, "-c", record, str(seen)],
    }


def test_the_built_adapter_runs_an_agent_stops_hook_and_lets_the_agent_stop(
    tmp_path: Path,
) -> None:
    seen = tmp_path / "seen.json"
    hook = recording(seen)

    done = adapter(tmp_path, {"agentStop": [hook]}, LEAD_STOP)

    assert done.returncode == 0, done.stderr
    assert json.loads(done.stdout) == {}
    assert json.loads(seen.read_text()) == {
        "event": "agentStop",
        "session": "abc123",
        "cwd": "/work/repo",
        "agent": None,
        "lead_role": None,
        "harness": "claude-code",
        "transcript_path": "/home/u/.claude/projects/p/abc123.jsonl",
        "launch_dir": None,
        "running": ["b1"],
        "response_model": None,
        "final_message": None,
        "waits": [],
        "requests": [],
        "messages": [],
    }


@pytest.mark.parametrize(
    ("event", "payload"),
    [("agentStart", SUBAGENT_START), ("promptExpansion", TYPED_SKILL)],
)
def test_the_built_adapter_tells_a_deny_at_an_event_with_no_tool_and_never_denies(
    tmp_path: Path, event: str, payload: JsonObject
) -> None:
    manifest: JsonObject = {
        event: [declared("no", None, 'print(\'{"decision": "deny", "reason": "no"}\')')]
    }

    done = adapter(tmp_path, manifest, payload)

    assert done.returncode == 0, done.stderr
    specific = cast("dict[str, JsonObject]", json.loads(done.stdout))[
        "hookSpecificOutput"
    ]
    assert specific == {
        "hookEventName": payload["hook_event_name"],
        "additionalContext": "hook no: bad output: only beforeTool may set ['decision', 'reason']",
    }


def test_a_subagents_failed_request_is_its_agent_error_with_claudes_text() -> None:
    assert parse_claude(SUBAGENT_FAILED, TOOLS, NO_TRANSCRIPT) == AgentError(
        SessionId("d603f942-1831-4d8a-96c9-4c6bb0af1d7f"),
        Path("/work/probe"),
        Spawned(Agent(AgentId("a7574cbf10c57090f"), Role("bad-child"))),
        ErrorKind.INVALID_REQUEST,
        cast("str", SUBAGENT_FAILED["last_assistant_message"]),
        harness=HARNESS,
        transcript=Path(
            "/home/u/.claude/projects/p/d603f942-1831-4d8a-96c9-4c6bb0af1d7f.jsonl"
        ),
    )


def test_the_leads_failed_request_is_an_agent_error_of_no_agent() -> None:
    event = parse_claude(LEAD_FAILED, TOOLS, NO_TRANSCRIPT)

    assert isinstance(event, AgentError)
    assert event.caller == Root(None)


@pytest.mark.parametrize(
    ("error", "kind"),
    [
        ("rate_limit", ErrorKind.RATE_LIMITED),
        ("authentication_failed", ErrorKind.AUTH_FAILED),
        ("oauth_org_not_allowed", ErrorKind.AUTH_FAILED),
        ("cloud_credential_error", ErrorKind.AUTH_FAILED),
        ("account_on_hold", ErrorKind.ACCOUNT_BLOCKED),
        ("billing_error", ErrorKind.ACCOUNT_BLOCKED),
        ("invalid_request", ErrorKind.INVALID_REQUEST),
        ("model_not_found", ErrorKind.INVALID_REQUEST),
        ("server_error", ErrorKind.SERVER_ERROR),
        ("max_output_tokens", ErrorKind.OUTPUT_LIMIT),
        ("unknown", ErrorKind.UNKNOWN),
    ],
)
def test_each_claude_error_is_its_neutral_kind(error: str, kind: ErrorKind) -> None:
    assert error_kind_of(SUBAGENT_FAILED | {"error": error}) == kind


@given(st.text().filter(lambda e: e not in CLAUDE_ERRORS) | st.none() | st.integers())
def test_any_error_claude_has_not_named_is_unknown_never_a_failed_hook(
    error: str | int | None,
) -> None:
    assert error_kind_of(SUBAGENT_FAILED | {"error": error}) == ErrorKind.UNKNOWN


def test_a_failed_request_with_no_error_text_falls_back_to_its_details() -> None:
    payload = LEAD_FAILED | {
        "last_assistant_message": "",
        "error_details": "429 Too Many Requests",
    }

    assert detail_of(payload) == "429 Too Many Requests"


def test_a_failed_request_with_no_text_at_all_has_an_empty_detail() -> None:
    payload = {k: v for k, v in LEAD_FAILED.items() if k != "last_assistant_message"}

    assert detail_of(payload) == ""


def error_kind_of(payload: JsonObject) -> ErrorKind:
    match parse_claude(payload, TOOLS, NO_TRANSCRIPT):
        case AgentError(kind=kind):
            return kind
        case other:
            raise AssertionError(f"not an agent error: {other!r}")


def detail_of(payload: JsonObject) -> str:
    match parse_claude(payload, TOOLS, NO_TRANSCRIPT):
        case AgentError(detail=detail):
            return detail
        case other:
            raise AssertionError(f"not an agent error: {other!r}")


SESSION_END_TRANSCRIPT = Path(cast("str", SESSION_END["transcript_path"]))


def test_a_session_end_is_the_sessions_end_with_no_agent() -> None:
    assert parse_claude(SESSION_END, TOOLS, NO_TRANSCRIPT) == SessionEnded(
        SessionId("d603f942-1831-4d8a-96c9-4c6bb0af1d7f"),
        Path("/work/probe"),
        EndReason.OTHER,
        harness=HARNESS,
        transcript=Path(
            "/home/u/.claude/projects/p/d603f942-1831-4d8a-96c9-4c6bb0af1d7f.jsonl"
        ),
    )


def test_a_session_end_carries_the_leads_context_peak_not_a_subagents() -> None:
    disk = transcripts(
        {
            SESSION_END_TRANSCRIPT: [
                *model_call("l1", 9_000),
                *model_call("l2", 180_000),
                *model_call("l3", 20_000),
            ],
            SESSION_END_TRANSCRIPT.with_suffix("")
            / "subagents"
            / "agent-a1.jsonl": model_call("s1", 500_000),
        }
    )

    match parse_claude(SESSION_END, TOOLS, disk):
        case SessionEnded(context_peak=peak):
            assert peak == 180_000
        case other:
            raise AssertionError(f"not a session end: {other!r}")


@pytest.mark.parametrize(
    ("reason", "neutral"),
    [
        ("clear", EndReason.CLEARED),
        ("resume", EndReason.RESUMED),
        ("logout", EndReason.LOGGED_OUT),
        ("prompt_input_exit", EndReason.EXITED),
        ("other", EndReason.OTHER),
        ("bypass_permissions_disabled", EndReason.OTHER),
    ],
)
def test_each_session_end_reason_is_its_neutral_reason(
    reason: str, neutral: EndReason
) -> None:
    match parse_claude(SESSION_END | {"reason": reason}, TOOLS, NO_TRANSCRIPT):
        case SessionEnded(reason=read):
            assert read == neutral
        case other:
            raise AssertionError(f"not a session end: {other!r}")


@pytest.mark.parametrize(
    ("event", "payload", "wire"),
    [
        pytest.param(
            "agentError",
            SUBAGENT_FAILED,
            {
                "event": "agentError",
                "agent": {
                    "id": "a7574cbf10c57090f",
                    "role": "bad-child",
                    "prompt": None,
                },
                "lead_role": None,
                "error_type": "invalid_request",
                "detail": SUBAGENT_FAILED["last_assistant_message"],
            },
            id="a failed request",
        ),
        pytest.param(
            "sessionEnded",
            SESSION_END,
            {
                "event": "sessionEnded",
                "agent": None,
                "lead_role": None,
                "reason": "other",
                "context_peak_tokens": None,
                "messages": [],
            },
            id="a session's end",
        ),
    ],
)
def test_the_built_adapter_runs_an_end_events_hook_and_prints_nothing_for_claude(
    tmp_path: Path, event: str, payload: JsonObject, wire: JsonObject
) -> None:
    seen = tmp_path / "seen.json"
    hook = recording(seen)

    done = adapter(tmp_path, {event: [hook]}, payload)

    assert done.returncode == 0, done.stderr
    assert json.loads(done.stdout) == {}
    assert (
        json.loads(seen.read_text())
        == {
            "session": "d603f942-1831-4d8a-96c9-4c6bb0af1d7f",
            "cwd": "/work/probe",
            "harness": "claude-code",
            "transcript_path": "/home/u/.claude/projects/p/d603f942-1831-4d8a-96c9-4c6bb0af1d7f.jsonl",
            "launch_dir": None,
        }
        | wire
    )


# ---- A call auto mode blocked: Claude's PermissionDenied ---------------------------


@pytest.mark.parametrize(
    ("payload", "blocked"),
    [
        pytest.param(LEAD_DENIED, Root(None), id="lead"),
        pytest.param(
            WORKER_DENIED,
            Spawned(Agent(AgentId("a1b2"), Role("implementer"))),
            id="subagent",
        ),
    ],
)
def test_a_call_auto_mode_blocks_is_its_agents_denied_call(
    payload: JsonObject, blocked: Caller
) -> None:
    assert parse_claude(payload, TOOLS, NO_TRANSCRIPT) == ToolDenied(
        SessionId("abc123"),
        Path("/work/repo"),
        blocked,
        ShellCall("make deploy"),
        Reviewer(Denied(RuleName("Destructive or Unwanted Actions"))),
        "[Destructive or Unwanted Actions] It deploys unreviewed code.",
        harness=HARNESS,
        transcript=MAIN_TRANSCRIPT,
        call=CallId("toolu_10"),
    )


# How Claude's hooks docs say a reason starts when nothing was judged.
NOT_EVALUATED = "Auto mode could not evaluate this action and is blocking it for safety"
CLASSIFIER_DOWN = "Classifier unavailable"


@pytest.mark.parametrize(
    ("reason", "verdict"),
    [
        (
            "[Irreversible Local Destruction]",
            Denied(RuleName("Irreversible Local Destruction")),
        ),
        (
            "[Unauthorized Access] It reads [another] token.",
            Denied(RuleName("Unauthorized Access")),
        ),
        # The pinned client's own text when the classifier names no reason.
        ("Blocked by classifier", Denied(None)),
        ("It pushes to main, against [Git Policy]", Denied(None)),
        ("", Denied(None)),
        ("[]", Denied(None)),
        ("[ ] It deploys.", Denied(None)),
        ("[Unauthorized\nAccess]", Denied(None)),
        ("[Unauthorized Access\n]", Denied(None)),
        ("[Unauthorized Access", Denied(None)),
        (NOT_EVALUATED, NoVerdict()),
        (f"{NOT_EVALUATED} \u2014 run with --debug for details", NoVerdict()),
        (CLASSIFIER_DOWN, Unavailable()),
        (f"{CLASSIFIER_DOWN} - blocking for safety", Unavailable()),
    ],
)
def test_each_reason_claude_gives_is_its_verdict(
    reason: str, verdict: ReviewerVerdict
) -> None:
    assert reviewed(reason) == (verdict, reason)


reasons = st.builds(
    str.__add__,
    st.sampled_from(["", NOT_EVALUATED, CLASSIFIER_DOWN])
    | st.builds("[{}]".format, st.text() | st.sampled_from(["", " ", "\n", "a\nb"])),
    st.text(),
)


@given(reasons)
def test_any_reason_gives_a_verdict_its_rule_one_line_and_its_text_verbatim(
    reason: str,
) -> None:
    verdict, told = reviewed(reason)

    assert told == reason
    match verdict:
        case Denied(rule=rule) if rule is not None:
            assert reason.startswith(f"[{rule}]")
            assert rule.strip()
            assert len(f"{rule}.".splitlines()) == 1
        case Denied() | NoVerdict() | Unavailable():
            pass


# No control character or line separator, so always one line.
rule_names = st.text(
    st.characters(exclude_categories=["C", "Zl", "Zp"], exclude_characters="]")
).filter(str.strip)


@given(rule_names, st.text())
def test_a_rule_reads_back_whatever_its_name_and_the_text_after_it(
    rule: str, rest: str
) -> None:
    verdict, _ = reviewed(f"[{rule}]{rest}")

    assert verdict == Denied(RuleName(rule))


@given(st.text())
def test_an_outage_reads_as_one_whatever_follows_its_first_words(rest: str) -> None:
    assert reviewed(NOT_EVALUATED + rest)[0] == NoVerdict()
    assert reviewed(CLASSIFIER_DOWN + rest)[0] == Unavailable()


def reviewed(reason: str) -> tuple[ReviewerVerdict, str]:
    """The verdict and the text of a call blocked for `reason`."""
    match parse_claude(LEAD_DENIED | {"reason": reason}, TOOLS, NO_TRANSCRIPT):
        case ToolDenied(denier=Reviewer(verdict=verdict), reason=told):
            return verdict, told
        case other:
            raise AssertionError(f"not a reviewer's denial: {other!r}")


def test_a_blocked_call_of_another_tool_tells_its_claude_name_alone() -> None:
    payload: JsonObject = {
        **LEAD_DENIED,
        "tool_name": "WebFetch",
        "tool_input": {"url": "https://example.com/?key=hidden", "command": "hidden"},
    }

    event = parse_claude(payload, TOOLS, NO_TRANSCRIPT)

    assert isinstance(event, ToolDenied)
    assert event.denied == OtherCall(ToolName("WebFetch"))
    assert "hidden" not in emit_event(event)


@pytest.mark.parametrize(
    ("payload", "agent"),
    [
        pytest.param(LEAD_DENIED, None, id="lead"),
        pytest.param(
            WORKER_DENIED,
            {"id": "a1b2", "role": "implementer", "prompt": None},
            id="subagent",
        ),
    ],
)
def test_the_built_adapter_hands_a_blocked_call_to_its_hook_and_answers_nothing(
    tmp_path: Path, payload: JsonObject, agent: JsonObject | None
) -> None:
    seen = tmp_path / "seen.json"

    done = adapter(tmp_path, {"toolDenied": [recording(seen)]}, payload)

    assert done.returncode == 0, done.stderr
    assert json.loads(done.stdout) == {}
    assert json.loads(seen.read_text()) == {
        "event": "toolDenied",
        "session": "abc123",
        "cwd": "/work/repo",
        "agent": agent,
        "lead_role": None,
        "harness": "claude-code",
        "transcript_path": "/home/u/.claude/projects/p/abc123.jsonl",
        "launch_dir": None,
        "call": "toolu_10",
        "denied": {"type": "shell", "command": "make deploy"},
        "denier": {
            "type": "reviewer",
            "verdict": "denied",
            "rule": "Destructive or Unwanted Actions",
        },
        "reason": "[Destructive or Unwanted Actions] It deploys unreviewed code.",
    }


# ---- The tool-call timing log: one line per call a PostToolUse(Failure) ends ------

# A failed Bash call, as the hooks docs show a PostToolUseFailure: no
# tool_response, the error text first line `Exit code N`.
FAILED: JsonObject = {
    **COMMON,
    **WORKER,
    "hook_event_name": "PostToolUseFailure",
    "tool_name": "Bash",
    "tool_input": {"command": "false", "description": "Fail"},
    "tool_use_id": "toolu_04",
    "error": "Exit code 1\n",
    "is_interrupt": False,
    "duration_ms": 12,
}
END = datetime(2026, 12, 13, 1, 2, 3, tzinfo=UTC)


def logged(payload: JsonObject) -> JsonObject:
    """The line the adapter logs for `payload`, built as main builds it."""
    ended = tool_call_ended(payload, TOOLS, END)
    assert ended is not None
    return cast("JsonObject", json.loads(tool_call_line(ended)))


def test_a_shell_call_that_ran_logs_its_command_duration_and_no_error() -> None:
    assert logged(RAN | {"duration_ms": 1496}) == {
        "end": "2026-12-13T01:02:03.000Z",
        "duration_ms": 1496,
        "call": "toolu_03",
        "tool": "Bash",
        "session": "abc123",
        "role": "implementer",
        "cwd": "/work/repo",
        "cmd": "gh pr create --draft",
        "error": None,
        "background": False,
    }


@pytest.mark.parametrize(
    ("failure", "error"),
    [
        pytest.param({}, "Exit code 1", id="exit code"),
        pytest.param({"is_interrupt": True}, "interrupted", id="interrupted"),
        pytest.param({"error": "Permission denied"}, "_OTHER", id="other text"),
        pytest.param({"error": None}, "_OTHER", id="no error text"),
    ],
)
def test_a_failed_call_logs_its_error_class_never_its_text(
    failure: JsonObject, error: str
) -> None:
    assert logged(FAILED | failure)["error"] == error


@pytest.mark.parametrize(
    ("error", "is_interrupt", "expected"),
    [
        pytest.param("Exit code 1", None, ExitCode(1), id="exit code"),
        pytest.param("Exit code 2\nno such file", False, ExitCode(2), id="first line"),
        pytest.param("Exit code 007", None, ExitCode(7), id="leading zeros"),
        pytest.param("Exit code 1", True, Interrupted(), id="interrupt wins"),
        pytest.param(None, True, Interrupted(), id="interrupt with no error"),
        pytest.param("Exit code 1", 1, ExitCode(1), id="interrupt only when true"),
        pytest.param("Exit code " + chr(0x661), None, Other(), id="non-ASCII digit"),
        pytest.param("Exit code -1", None, Other(), id="negative"),
        pytest.param("Exit code 1 (killed)", None, Other(), id="trailing text"),
        pytest.param("note\nExit code 1", None, Other(), id="not the first line"),
        pytest.param("exit code 1", None, Other(), id="lower case"),
        pytest.param("Exit code 12345678901", None, Other(), id="over 32 bits"),
        pytest.param("Exit code " + "9" * 5000, None, Other(), id="too long for int"),
        pytest.param("File does not exist.", None, Other(), id="free text"),
        pytest.param("", None, Other(), id="empty"),
        pytest.param(None, None, Other(), id="no error"),
        pytest.param(["Exit code 1"], None, Other(), id="not a string"),
    ],
)
def test_a_failed_shell_calls_error_is_classified_never_kept_as_text(
    error: Json, is_interrupt: Json, expected: ExitCode | Interrupted | Other
) -> None:
    assert classify_error(Shell("false", background=False), error, is_interrupt) == (
        expected
    )


@pytest.mark.parametrize(
    ("is_interrupt", "expected"),
    [
        pytest.param(None, Other(), id="exit code words"),
        pytest.param(True, Interrupted(), id="interrupted"),
    ],
)
def test_only_a_shell_call_has_an_exit_code(
    is_interrupt: Json, expected: Interrupted | Other
) -> None:
    assert classify_error(OtherTool(), "Exit code 1", is_interrupt) == expected


def test_another_tools_failure_that_reads_like_an_exit_code_logs_other() -> None:
    read: JsonObject = {"tool_name": "Read", "tool_input": {"file_path": "/x"}}

    assert logged(FAILED | read | {"error": "Exit code 1"})["error"] == "_OTHER"


@given(st.integers(min_value=0, max_value=2**32 - 1), st.text())
def test_an_exit_code_reads_back_and_is_logged_as_its_number(
    code: int, rest: str
) -> None:
    assert logged(FAILED | {"error": f"Exit code {code}\n{rest}"})["error"] == (
        f"Exit code {code}"
    )


@given(json_values, json_values)
def test_any_error_payload_logs_one_of_the_four_forms(
    error: Json, is_interrupt: Json
) -> None:
    line = logged(FAILED | {"error": error, "is_interrupt": is_interrupt})

    assert isinstance(line["error"], str)
    assert ERROR_FORM.fullmatch(line["error"])


def test_a_background_shell_call_is_logged_as_background() -> None:
    shell: JsonObject = {"command": "sleep 9", "run_in_background": True}
    background: JsonObject = {"tool_input": shell}

    assert logged(RAN | background)["background"] is True


def test_a_tool_other_than_the_shell_logs_its_claude_name_and_no_command() -> None:
    search: JsonObject = {"tool_name": "WebSearch", "tool_input": {"query": "x"}}
    line = logged(RAN | search)

    assert (line["tool"], line["cmd"], line["background"]) == ("WebSearch", None, False)


def test_the_lead_logs_its_lead_role() -> None:
    assert logged(LEAD_RAN | {"agent_type": "review-lead"})["role"] == "review-lead"


@pytest.mark.parametrize("duration", [None, True, "12", 1.5])
def test_a_duration_claude_sends_as_no_integer_is_logged_as_none(
    duration: Json,
) -> None:
    assert logged(RAN | {"duration_ms": duration})["duration_ms"] is None


@given(
    st.dictionaries(
        st.sampled_from(["duration_ms", "error", "is_interrupt"]), json_values
    ),
    json_values,
)
def test_a_call_logs_one_line_whatever_shape_its_timing_fields_take(
    fields: JsonObject, background: Json
) -> None:
    shell: JsonObject = {
        "tool_input": {"command": "false", "run_in_background": background}
    }

    ended = tool_call_ended(FAILED | fields | shell, TOOLS, END)

    assert ended is not None
    assert tool_call_line(ended).count(b"\n") == 1


@pytest.mark.parametrize(
    "payload",
    [
        pytest.param(SPAWN, id="subagent spawn"),
        pytest.param(SHELL_CALL, id="shell call about to run"),
    ],
)
def test_an_event_that_ends_no_tool_call_logs_nothing(payload: JsonObject) -> None:
    assert tool_call_ended(payload, TOOLS, END) is None


def test_the_built_adapter_logs_a_call_that_ran_after_its_hooks(
    tmp_path: Path,
) -> None:
    done = adapter(tmp_path, {"afterTool": [echo("tool")]}, RAN)

    assert echoed(done) == "shell"
    assert [line["call"] for line in tool_call_lines(tmp_path)] == ["toolu_03"]


def test_the_built_adapter_answers_a_failed_call_with_nothing_and_logs_it(
    tmp_path: Path,
) -> None:
    seen = tmp_path / "seen.json"

    done = adapter(tmp_path, {"afterTool": [recording(seen)]}, FAILED)

    assert (done.returncode, done.stderr, json.loads(done.stdout)) == (0, "", {})
    assert not seen.exists()
    assert [(line["call"], line["error"]) for line in tool_call_lines(tmp_path)] == [
        ("toolu_04", "Exit code 1")
    ]


def test_the_built_adapter_appends_each_call_to_the_days_file(tmp_path: Path) -> None:
    for payload in (RAN, FAILED):
        _ = adapter(tmp_path, {}, payload)

    assert [line["call"] for line in tool_call_lines(tmp_path)] == [
        "toolu_03",
        "toolu_04",
    ]


def test_the_built_adapter_keeps_the_log_private(tmp_path: Path) -> None:
    _ = adapter(tmp_path, {}, FAILED)

    folder = tmp_path / "state" / "agents" / "tool-calls"
    (day,) = folder.glob("*.jsonl")
    assert (folder.stat().st_mode & 0o777, day.stat().st_mode & 0o777) == (
        0o700,
        0o600,
    )


@pytest.mark.parametrize("payload", [RAN, FAILED], ids=["ran", "failed"])
def test_the_built_adapter_answers_the_same_when_the_log_cannot_be_written(
    tmp_path: Path, payload: JsonObject
) -> None:
    blocked = tmp_path / "not-a-dir"
    _ = blocked.write_text("")
    manifest: JsonObject = {"afterTool": [echo("call")]}
    logged_dir = tmp_path / "logged"
    logged_dir.mkdir()

    writable = adapter(logged_dir, manifest, payload)
    broken = adapter(tmp_path, manifest, payload, {"XDG_STATE_HOME": str(blocked)})

    assert (broken.returncode, broken.stderr, broken.stdout) == (
        0,
        "",
        writable.stdout,
    )


def test_the_built_adapter_logs_nothing_at_an_event_that_ends_no_call(
    tmp_path: Path,
) -> None:
    done = adapter(tmp_path, {}, SPAWN)

    assert done.returncode == 0, done.stderr
    assert not (tmp_path / "state").exists()


def test_the_built_adapter_refuses_a_failed_call_it_cannot_read(tmp_path: Path) -> None:
    unreadable = {k: v for k, v in FAILED.items() if k != "tool_name"}

    done = adapter(tmp_path, {}, unreadable)

    assert done.returncode == 1
    assert done.stderr.startswith("agent-hook-claude: a PostToolUseFailure lacks")
    assert not (tmp_path / "state").exists()


# ---- What the person said to the lead ----------------------------------------------

LEAD_CALL: JsonObject = {k: v for k, v in SHELL_CALL.items() if k not in WORKER}


def messages_of(payload: JsonObject, disk: Reads) -> tuple[HumanMessage, ...]:
    match parse_claude(payload, TOOLS, disk):
        case (
            BeforeTool(messages=messages)
            | AgentStop(messages=messages)
            | SessionEnded(messages=messages)
        ):
            return messages
        case other:
            pytest.fail(f"carries no messages: {other!r}")


def message(message_id: str, at: str, text: str) -> HumanMessage:
    return HumanMessage(MessageId(message_id), text, utc(at))


NINE, TEN = "2027-01-02T09:00:00.000Z", "2027-01-02T10:00:00.000Z"
TWO_SAID = [
    human("u1", NINE, "Fix the build."),
    *model_call("m1", 1_000, bash("toolu_01", "make")),
    queued("u2", TEN, "Skip the cache."),
]


@pytest.mark.parametrize(
    "payload",
    [
        pytest.param(LEAD_CALL, id="a tool call"),
        pytest.param(LEAD_STOP, id="a stop"),
        pytest.param(
            COMMON | {"hook_event_name": "SessionEnd", "reason": "other"},
            id="a session's end",
        ),
    ],
)
def test_the_leads_event_carries_what_the_person_said_oldest_first(
    payload: JsonObject,
) -> None:
    disk = transcripts({MAIN_TRANSCRIPT: TWO_SAID})

    assert messages_of(payload, disk) == (
        message("u1", NINE, "Fix the build."),
        message("u2", TEN, "Skip the cache."),
    )


@pytest.mark.parametrize("payload", [SHELL_CALL, WORKER_STOP])
def test_a_subagents_event_carries_no_message_though_it_names_the_leads_transcript(
    payload: JsonObject,
) -> None:
    disk = transcripts({MAIN_TRANSCRIPT: TWO_SAID, WORKER_TRANSCRIPT: TWO_SAID})

    assert messages_of(payload, disk) == ()


@pytest.mark.parametrize(
    ("content", "text"),
    [
        pytest.param("  As\n typed. ", "  As\n typed. ", id="a string"),
        pytest.param(
            [{"type": "text", "text": "One."}, {"type": "text", "text": "Two."}],
            "One.\nTwo.",
            id="a list of texts",
        ),
        pytest.param(
            [
                {"type": "text", "text": "Like this:"},
                {"type": "image", "source": {"type": "base64", "data": "iVBOR"}},
            ],
            "Like this:\n[image]",
            id="a text and an image",
        ),
        pytest.param([{"type": "image"}], "[image]", id="an image alone"),
        pytest.param(
            """<command-message>engineer</command-message>
<command-name>/engineer</command-name>
<command-args>Fix it.
Keep <b>tags</b>.</command-args>""",
            "/engineer Fix it.\nKeep <b>tags</b>.",
            id="a typed skill",
        ),
        pytest.param(
            "<command-message>qa</command-message>\n<command-name>/qa</command-name>",
            "/qa",
            id="a typed skill with no words",
        ),
        pytest.param(
            "Why is <command-name>/qa</command-name> here?",
            "Why is <command-name>/qa</command-name> here?",
            id="a question about the tags",
        ),
    ],
)
@pytest.mark.parametrize("logged_as", [human, queued])
def test_a_message_reads_as_typed(
    logged_as: Callable[[str, str, Json], JsonObject], content: Json, text: str
) -> None:
    disk = transcripts({MAIN_TRANSCRIPT: [logged_as("u1", NINE, content)]})

    assert messages_of(LEAD_CALL, disk) == (message("u1", NINE, text),)


# Lines that are no person's words, though they hold them or the mark.
NOT_SAID: dict[str, JsonObject | bytes] = {
    "a task notification": human(
        "n1", NINE, "<task-notification>done", origin="task-notification"
    ),
    "a peer's message": human("n2", NINE, "A peer says hi.", origin="peer"),
    "a queued notification": queued(
        "n3", NINE, "<task-notification>done", origin="task-notification"
    ),
    "a hook's text": meta(NINE),
    "a scheduled prompt": prompt(NINE, "Check the build.") | {"uuid": "n4"},
    "a tool's result": tool_result("toolu_01"),
    "a call whose input holds the mark": assistant(
        "m1",
        {"input_tokens": 3},
        {"type": "tool_use", "name": "x", "input": {"origin": {"kind": "human"}}},
    ),
    "an empty message": human("n5", NINE, " \n"),
    "a message with no time": human("n6", "yesterday", "Hi."),
    "a message with no id": human("", NINE, "Hi."),
    "a broken line": json.dumps(human("n7", NINE, "Hi.")).encode()[:-5],
    "bytes that are no text": b'{"kind":"human"}\xff',
}


@pytest.mark.parametrize(
    "line", [pytest.param(line, id=name) for name, line in NOT_SAID.items()]
)
def test_a_line_the_person_did_not_say_is_skipped(line: JsonObject | bytes) -> None:
    disk = on_disk(
        lambda _: [raw(line), raw(human("u1", TEN, "Go on."))],
    )

    assert messages_of(LEAD_CALL, disk) == (message("u1", TEN, "Go on."),)


def raw(line: JsonObject | bytes) -> bytes:
    """A line as Claude writes it: compact, and not escaped to ASCII."""
    match line:
        case bytes():
            return line
        case _:
            return json.dumps(line, separators=(",", ":"), ensure_ascii=False).encode()


def no_line(_: Path) -> list[bytes]:
    return []


# The person's words read from a real file, and nothing else of it.
REAL_FILE = Reads(no_line, no_line, no_line, no_line, human_lines)


def test_no_transcript_gives_no_message(tmp_path: Path) -> None:
    assert messages_of(at(tmp_path, LEAD_CALL), REAL_FILE) == ()
    assert messages_of(without_key(LEAD_CALL, "transcript_path"), REAL_FILE) == ()


def test_a_message_whose_line_holds_the_mark_twice_is_carried_once(
    tmp_path: Path,
) -> None:
    line = human("u1", NINE, "Go on.") | {"also": "human"}
    _ = (tmp_path / "abc123.jsonl").write_bytes(raw(line))

    assert messages_of(at(tmp_path, LEAD_CALL), REAL_FILE) == (
        message("u1", NINE, "Go on."),
    )


# Any text a file can hold, its first character one that is typed.
typed_words = st.text(st.characters(exclude_categories=["Cs"])).map(lambda s: "." + s)


@given(
    st.lists(
        st.tuples(st.sampled_from((human, queued)), typed_words)
        | st.sampled_from([*NOT_SAID.values()])
    ),
    st.booleans(),
)
def test_a_file_gives_every_message_once_in_order_and_nothing_else(
    tmp_path_factory: pytest.TempPathFactory,
    steps: list[
        tuple[Callable[[str, str, Json], JsonObject], str] | JsonObject | bytes
    ],
    ended: bool,  # noqa: FBT001 - hypothesis passes it by position
) -> None:
    written_lines = [
        raw(step[0](f"u{n}", NINE, step[1]) if isinstance(step, tuple) else step)
        for n, step in enumerate(steps)
    ]
    folder = tmp_path_factory.mktemp("said")
    _ = (folder / "abc123.jsonl").write_bytes(
        b"\n".join(written_lines) + (b"\n" if ended else b"")
    )

    assert messages_of(at(folder, LEAD_CALL), REAL_FILE) == tuple(
        message(f"u{n}", NINE, step[1])
        for n, step in enumerate(steps)
        if isinstance(step, tuple)
    )


def test_the_built_adapter_hands_a_hook_every_message_of_a_long_session(
    tmp_path: Path,
) -> None:
    # Both lie before the last TAIL_BYTES: only a read past the tail finds them.
    write_transcript(
        tmp_path / "abc123.jsonl", WORKER_SO_FAR, filler=TAIL_BYTES, head=TWO_SAID
    )

    done = adapter(
        tmp_path, {"beforeTool": [echo("messages")]}, at(tmp_path, LEAD_CALL)
    )

    assert echoed(done) == [
        {"id": "u1", "text": "Fix the build.", "sent": NINE},
        {"id": "u2", "text": "Skip the cache.", "sent": TEN},
    ]


# ---- Watchdog waits: the lead's stop reads them from its last turn --------------


def utc(text: str) -> datetime:
    return datetime.fromisoformat(text).astimezone(UTC)


def waits_of(payload: JsonObject, disk: Reads) -> tuple[WatchdogWait, ...]:
    match parse_claude(payload, TOOLS, disk):
        case AgentStop(waits=waits):
            return waits
        case other:
            pytest.fail(f"no stop: {other!r}")


def test_the_leads_stop_carries_the_waits_of_its_last_turn_oldest_first() -> None:
    disk = transcripts({MAIN_TRANSCRIPT: WATCHDOG_TURN})

    assert waits_of(LEAD_STOP, disk) == (
        watchdog_wait(
            utc("2026-12-04T00:18:11.717Z"), utc("2026-12-04T03:50:04.135Z"), 4, 401
        ),
        watchdog_wait(
            utc("2026-12-04T03:52:00.000Z"), utc("2026-12-04T03:52:30.500Z"), 2, 529
        ),
    )


def test_a_subagents_stop_carries_no_waits_even_when_the_lead_waited() -> None:
    disk = transcripts(
        {MAIN_TRANSCRIPT: WATCHDOG_TURN, WORKER_TRANSCRIPT: WATCHDOG_TURN}
    )

    assert waits_of(SUBAGENT_STOP, disk) == ()


def test_a_stop_with_no_transcript_to_read_carries_no_waits() -> None:
    assert waits_of(LEAD_STOP, NO_TRANSCRIPT) == ()
    assert waits_of(without_key(LEAD_STOP, "transcript_path"), NO_TRANSCRIPT) == ()


def without_key(payload: JsonObject, key: str) -> JsonObject:
    return {k: v for k, v in payload.items() if k != key}


def lines(*objects: JsonObject | bytes) -> list[bytes]:
    """Transcript lines newest first, as the adapter reads them back."""
    return [
        line if isinstance(line, bytes) else json.dumps(line).encode()
        for line in reversed(objects)
    ]


def test_lines_that_are_no_prompt_attempt_or_reply_are_skipped() -> None:
    newest_first = lines(
        prompt("2026-12-04T10:00:00.000Z", "go"),
        api_error("2026-12-04T10:00:01.000Z", 429),
        b'{"type": "system", "subtype": "api_err',
        b"\xff\xfe",
        api_error("yesterday", 429),
        api_error("2026-12-04T10:00:30", 429),
        {
            "type": "system",
            "subtype": "api_error",
            "timestamp": "2026-12-04T10:00:40.000Z",
        },
        reply("2026-12-04T10:01:00.000Z", "back"),
    )

    assert turn_waits(newest_first) == (
        watchdog_wait(
            utc("2026-12-04T10:00:01.000Z"), utc("2026-12-04T10:01:00.000Z"), 1, 429
        ),
    )


def test_a_skills_text_or_a_tools_result_does_not_begin_a_turn() -> None:
    newest_first = lines(
        prompt("2026-12-04T10:00:00.000Z", "go"),
        api_error("2026-12-04T10:00:01.000Z", 529),
        meta("2026-12-04T10:00:02.000Z"),
        tool_result("toolu_01"),
        api_error("2026-12-04T10:00:31.000Z", 529),
    )

    assert turn_waits(newest_first) == (
        watchdog_wait(
            utc("2026-12-04T10:00:01.000Z"), utc("2026-12-04T10:00:31.000Z"), 2, 529
        ),
    )


def test_a_wait_takes_the_status_of_its_last_attempt_that_got_one() -> None:
    newest_first = lines(
        prompt("2026-12-04T10:00:00.000Z", "go"),
        api_error("2026-12-04T10:00:01.000Z", 429),
        api_error("2026-12-04T10:00:31.000Z", None),
        reply("2026-12-04T10:01:00.000Z", "back"),
        api_error("2026-12-04T10:02:00.000Z", None),
        reply("2026-12-04T10:03:00.000Z", "back again"),
    )

    assert turn_waits(newest_first) == (
        watchdog_wait(
            utc("2026-12-04T10:00:01.000Z"), utc("2026-12-04T10:01:00.000Z"), 2, 429
        ),
    )


def test_the_turn_is_read_back_only_to_its_prompt() -> None:
    def newest_first() -> Iterator[bytes]:
        yield from lines(
            prompt("2026-12-04T10:00:00.000Z", "go"),
            api_error("2026-12-04T10:00:01.000Z", 429),
            reply("2026-12-04T10:01:00.000Z", "back"),
        )
        pytest.fail("read past the turn's prompt")

    assert len(turn_waits(newest_first())) == 1


# One line of a generated turn: a failed attempt with its status, a reply,
# Claude's bookkeeping, or a tool's result; each a second after the last.
turn_lines = st.lists(
    st.one_of(
        st.sampled_from((429, 529, 500)).map(lambda status: ("error", status)),
        st.just(("reply", None)),
        st.just(("noise", None)),
        st.just(("result", None)),
    )
)


def written(steps: list[tuple[str, int | None]], start: datetime) -> list[JsonObject]:
    def line(kind: str, status: int | None, at: str) -> JsonObject:
        match kind:
            case "error":
                return api_error(at, status)
            case "reply":
                return reply(at, "ok")
            case "result":
                return tool_result("toolu_01")
            case _:
                return {"type": "attachment", "timestamp": at}

    return [
        line(kind, status, f"{start + timedelta(seconds=n):%Y-%m-%dT%H:%M:%S}.000Z")
        for n, (kind, status) in enumerate(steps, start=1)
    ]


@given(turn_lines, turn_lines)
def test_a_turns_waits_are_disjoint_ordered_and_count_its_failed_attempts(
    before: list[tuple[str, int | None]], turn: list[tuple[str, int | None]]
) -> None:
    start = datetime(2026, 12, 4, tzinfo=UTC)
    transcript = [
        *written(before, start),
        prompt("2026-12-05T00:00:00.000Z", "go"),
        *written(turn, start + timedelta(days=1)),
    ]

    waits = turn_waits(lines(*transcript))

    assert all(wait.start <= wait.end for wait in waits)
    assert all(earlier.end <= later.start for earlier, later in pairwise(waits))
    assert sum(wait.attempts for wait in waits) == sum(
        kind == "error" for kind, _ in turn
    )


@given(st.lists(st.binary().map(lambda b: b.replace(b"\n", b""))), st.integers(1, 64))
def test_a_file_reads_back_newest_line_first_in_any_block_size(
    tmp_path_factory: pytest.TempPathFactory, written_lines: list[bytes], block: int
) -> None:
    path = tmp_path_factory.mktemp("back") / "t.jsonl"
    content = b"\n".join(written_lines)
    _ = path.write_bytes(content)

    assert list(lines_backwards(path, block)) == content.split(b"\n")[::-1]


def test_an_unreadable_file_reads_back_no_line(tmp_path: Path) -> None:
    assert list(lines_backwards(tmp_path / "none.jsonl")) == []


def test_the_built_adapter_sends_the_leads_waits_with_its_stop(tmp_path: Path) -> None:
    seen = tmp_path / "seen.json"
    hook = recording(seen)
    write_transcript(tmp_path / "abc123.jsonl", WATCHDOG_TURN)

    done = adapter(tmp_path, {"agentStop": [hook]}, at(tmp_path, LEAD_STOP))

    assert done.returncode == 0, done.stderr
    assert json.loads(seen.read_text())["waits"] == [
        {
            "start_time": "2026-12-04T00:18:11.717Z",
            "end_time": "2026-12-04T03:50:04.135Z",
            "attempts": 4,
            "http_response_status_code": 401,
        },
        {
            "start_time": "2026-12-04T03:52:00.000Z",
            "end_time": "2026-12-04T03:52:30.500Z",
            "attempts": 2,
            "http_response_status_code": 529,
        },
    ]


# ---- The hold: same-role siblings wait for the first one's prompt cache ----------


@given(
    now=st.floats(min_value=0, max_value=1e7), ago=st.floats(min_value=-1, max_value=4)
)
def test_a_wait_is_more_than_nothing_and_never_over_3_s(now: float, ago: float) -> None:
    match turn(now, now - ago):
        case Wait(seconds=seconds):
            assert 0 < seconds <= 3
        case Lead():
            pass


@given(
    now=st.floats(min_value=0, max_value=1e7),
    ago=st.floats(min_value=0.001, max_value=2.999),
)
def test_a_sibling_of_a_start_in_the_last_3_s_waits_until_3_s_after_it(
    now: float, ago: float
) -> None:
    match turn(now, now - ago):
        case Wait(seconds=seconds):
            assert abs(seconds + ago - 3) < 1e-6
        case Lead():
            pytest.fail("led")


@given(
    now=st.floats(min_value=0, max_value=1e7),
    ago=st.floats(max_value=-0.001)
    | st.floats(min_value=3.001)
    | st.just(float("nan")),
)
def test_a_start_outside_the_last_3_s_leads(now: float, ago: float) -> None:
    assert turn(now, now - ago) == Lead()


def test_a_role_with_no_start_leads() -> None:
    assert turn(100.0, None) == Lead()


@dataclass
class FakeClock:
    """A monotonic clock only a sleep moves; it refuses what time.sleep does."""

    at: float

    def now(self) -> float:
        return self.at

    def sleep(self, seconds: float) -> None:
        if seconds < 0:
            raise ValueError("sleep length must be non-negative")
        self.at += seconds


def goes_at(
    home: Path, started: float, role: str = "reviewer", session: str = "s1"
) -> float:
    """When an agent whose hook began at `started` is let go."""
    clock = FakeClock(started)
    hold_sibling(home, SessionId(session), Role(role), clock.now, clock.sleep)
    return clock.at


def starts_file(home: Path) -> Path:
    return home / "agents" / "agent-starts" / "starts.json"


def written_starts(home: Path, content: bytes) -> Path:
    file = starts_file(home)
    file.parent.mkdir(parents=True)
    _ = file.write_bytes(content)
    return file


def test_the_first_agent_of_a_role_goes_at_once_and_its_siblings_3_s_after_it(
    tmp_path: Path,
) -> None:
    gone = [goes_at(tmp_path, started) for started in (100.0, 100.0, 100.25, 102.5)]

    assert gone == [100.0, 103.0, 103.0, 103.0]


def test_an_agent_that_starts_3_s_after_the_first_leads_the_next_burst(
    tmp_path: Path,
) -> None:
    gone = [goes_at(tmp_path, started) for started in (100.0, 103.0, 104.0)]

    assert gone == [100.0, 103.0, 106.0]


@pytest.mark.parametrize(
    ("role", "session"),
    [
        pytest.param("implementer", "s1", id="another role"),
        pytest.param("reviewer", "s2", id="another session"),
    ],
)
def test_an_agent_of_another_role_or_session_is_not_held(
    tmp_path: Path, role: str, session: str
) -> None:
    _ = goes_at(tmp_path, 100.0)

    assert goes_at(tmp_path, 101.0, role, session) == 101.0


def test_another_roles_start_in_between_keeps_the_first_roles_hold(
    tmp_path: Path,
) -> None:
    _ = goes_at(tmp_path, 100.0, "reviewer")
    _ = goes_at(tmp_path, 101.0, "implementer")

    assert goes_at(tmp_path, 102.0, "reviewer") == 103.0


@pytest.mark.parametrize(
    "content",
    [
        pytest.param(b'{"s1 reviewer": 99', id="cut short"),
        pytest.param(b"\xff\xfe", id="not UTF-8"),
        pytest.param(b"[" * 100_000, id="nested too deep"),
        pytest.param(b"[99.0]", id="a list"),
        pytest.param(b"null", id="null"),
        pytest.param(b'{"s1 reviewer": "99.0"}', id="a string start"),
        pytest.param(b'{"s1 reviewer": 99}', id="an integer start"),
        pytest.param(b'{"s1 reviewer": NaN}', id="not a number"),
        pytest.param(b'{"s1 reviewer": 97.0, "s1 qa": 5.0}', id="stale"),
        pytest.param(b'{"s1 reviewer": 100.5, "s1 qa": 1e9}', id="in the future"),
    ],
)
def test_a_map_with_no_live_start_holds_nobody_and_is_written_anew(
    tmp_path: Path, content: bytes
) -> None:
    file = written_starts(tmp_path, content)

    assert goes_at(tmp_path, 100.0) == 100.0
    assert json.loads(file.read_text()) == {"s1 reviewer": 100.0}


def test_a_lock_another_process_keeps_is_given_up_after_3_s(tmp_path: Path) -> None:
    clock = FakeClock(100.0)
    with written_starts(tmp_path, b"").open() as other:
        fcntl.flock(other, fcntl.LOCK_EX)

        with pytest.raises(BlockingIOError):
            hold_sibling(
                tmp_path, SessionId("s1"), Role("reviewer"), clock.now, clock.sleep
            )

    assert clock.at == 103.0


def test_the_wait_for_the_lock_and_the_hold_take_3_s_together(tmp_path: Path) -> None:
    clock = FakeClock(100.0)
    file = written_starts(tmp_path, b"")
    with file.open() as other:
        fcntl.flock(other, fcntl.LOCK_EX)

        def sleep_until_a_sibling_starts(seconds: float) -> None:
            clock.sleep(seconds)
            if clock.at >= 102 and not other.closed:
                _ = file.write_text(json.dumps({"s1 reviewer": clock.at}))
                other.close()

        hold_sibling(
            tmp_path,
            SessionId("s1"),
            Role("reviewer"),
            clock.now,
            sleep_until_a_sibling_starts,
        )

    assert clock.at == 103.0


# Its context is the time it runs at.
CLOCK = (
    "import json, time; print(json.dumps({'context': json.dumps(time.monotonic())}))"
)


def test_the_built_adapter_runs_a_siblings_hooks_3_s_after_the_first_start(
    tmp_path: Path,
) -> None:
    key = f"{SUBAGENT_START['session_id']} {SUBAGENT_START['agent_type']}"
    # The real clock, which the adapter's process shares. Only a lower bound is
    # asserted: a slow machine runs the hook later still.
    first = time.monotonic()
    _ = written_starts(tmp_path / "state", json.dumps({key: first}).encode())

    done = adapter(
        tmp_path, {"agentStart": [declared("clock", None, CLOCK)]}, SUBAGENT_START
    )

    ran_at = echoed(done)
    assert isinstance(ran_at, float)
    assert ran_at >= first + 3


@pytest.mark.parametrize("role", [None, ""], ids=["none", "empty"])
def test_the_built_adapter_holds_no_agent_without_a_role(
    tmp_path: Path, role: str | None
) -> None:
    done = adapter(
        tmp_path,
        {"agentStart": [echo("event")]},
        SUBAGENT_START | {"agent_type": role},
    )

    assert echoed(done) == "agentStart"
    assert not starts_file(tmp_path / "state").exists()


def test_the_built_adapter_starts_an_agent_with_its_context_when_the_hold_fails(
    tmp_path: Path,
) -> None:
    blocked = tmp_path / "not-a-dir"
    _ = blocked.write_text("")

    done = adapter(
        tmp_path,
        {"agentStart": [echo("event")]},
        SUBAGENT_START,
        {"XDG_STATE_HOME": str(blocked)},
    )

    assert (done.stderr, echoed(done)) == ("", "agentStart")
