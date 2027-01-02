"""The neutral hook contract and its dispatcher: events and results survive the
wire, results fold as a monoid, and a hook that fails never blocks a call."""

import json
import os
import sys
import tempfile
from dataclasses import replace
from datetime import UTC, datetime, timedelta, timezone
from pathlib import Path
from threading import Timer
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
    ByPlugin,
    CallId,
    ContextSize,
    Denial,
    Denied,
    DeniedCall,
    Denier,
    Deny,
    Effort,
    EndReason,
    ErrorKind,
    Event,
    EventName,
    EveryTool,
    ExitCode,
    Failed,
    Guard,
    Harness,
    Hook,
    HookName,
    HumanMessage,
    Interrupted,
    Json,
    MessageId,
    Model,
    ModelId,
    Note,
    NoVerdict,
    Observed,
    Origin,
    Other,
    OtherCall,
    OtherTool,
    PromptExpansion,
    ProviderName,
    Request,
    RequestId,
    Reviewer,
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
    Succeeded,
    Tool,
    ToolCallEnded,
    ToolDenied,
    ToolName,
    Unavailable,
    Verdict,
    WatchdogWait,
    append_tool_call,
    combine_notes,
    combine_verdicts,
    denied_call,
    dispatch_note,
    dispatch_verdict,
    emit_event,
    emit_result,
    event_name,
    guard_denials,
    hooks_for,
    may_edit,
    parse_event,
    parse_manifest,
    parse_note,
    parse_verdict,
    record_denials,
    run_note_hook,
    run_verdict_hook,
    state_home,
    tool_call_line,
    watchdog_wait,
)
from hook_programs import RECORD
from hypothesis import given
from hypothesis import strategies as st
from json_strategies import ERROR_FORM, json_objects, json_values

VOCABULARY = Path(__file__).with_name("vocabulary.json")

SESSION = SessionId("s1")
CWD = Path("/work/repo")
WORKER = Agent(AgentId("a1"), Role("implementer"))
LEAD = Root(None)
START = SessionStart(
    SESSION,
    CWD,
    LEAD,
    Source.RESUME,
    Harness("claude-code"),
    Path("/home/u/.claude/projects/p/s1.jsonl"),
    Model(ModelId("claude-opus-5-5"), None),
)
CLAUDE = Harness("claude-code")
TRANSCRIPT = Path("/home/u/.claude/projects/p/s1.jsonl")
SPAWN = BeforeTool(
    SESSION, CWD, LEAD, Tool.DELEGATE, {"prompt": "brief"}, harness=CLAUDE
)
RAN = AfterTool(
    SESSION,
    CWD,
    Spawned(WORKER),
    Tool.SHELL,
    {"command": "ls"},
    "a\nb\n",
    harness=CLAUDE,
)
STARTED = AgentStart(SESSION, CWD, WORKER, harness=CLAUDE)
TYPED = PromptExpansion(
    SESSION, CWD, LEAD, SkillName("engineer"), "fix the build", harness=CLAUDE
)
STOPPED = AgentStop(
    SESSION, CWD, Spawned(WORKER), (AgentId("a1"), AgentId("a2")), harness=CLAUDE
)
# The wire's keys every event carries.
COMMON: dict[str, Json] = {
    "session": "s1",
    "cwd": "/work/repo",
    "harness": "claude-code",
    "transcript_path": None,
    "launch_dir": None,
    "lead_role": None,
}

texts = st.text(min_size=1)
subagents = st.builds(
    Agent,
    st.none() | st.text().map(AgentId),
    st.none() | st.text().map(Role),
    st.none() | st.text(),
)
callers = st.builds(Root, st.none() | st.text().map(Role)) | st.builds(
    Spawned, subagents
)
counts = st.integers(min_value=0)
context_sizes = st.none() | st.builds(ContextSize, counts, st.none() | counts)
paths = st.text(alphabet="abc/", min_size=1).map(lambda p: Path("/" + p))
# A path as the kernel takes it: absolute and normalised.
abs_paths = st.lists(st.text(alphabet="abc", min_size=1)).map(
    lambda parts: Path("/" + "/".join(parts))
)
sessions = st.text().map(SessionId)
harnesses = texts.map(Harness)
calls = st.none() | st.text().map(CallId)
# Times as the wire carries them: UTC, to the millisecond.
times = st.datetimes(
    min_value=datetime(2000, 1, 1),  # noqa: DTZ001 - hypothesis takes naive bounds
    max_value=datetime(2100, 1, 1),  # noqa: DTZ001
    timezones=st.just(UTC),
).map(lambda time: time.replace(microsecond=time.microsecond // 1000 * 1000))
waits = st.builds(
    WatchdogWait,
    times,
    times,
    st.integers(min_value=1),
    st.integers(min_value=100, max_value=599),
).map(lambda wait: replace(wait, end=max(wait.start, wait.end)))
messages = st.builds(HumanMessage, texts.map(MessageId), st.text(), times)
models = st.builds(Model, texts.map(ModelId), st.none() | texts.map(ProviderName))
response_models = st.none() | st.text(min_size=1).map(ModelId)
requests = st.builds(
    Request,
    texts.map(RequestId),
    times,
    texts.map(ModelId),
    st.builds(ByHook, st.none() | texts.map(Effort)) | st.just(ByPlugin()),
    counts,
    counts,
    counts,
    counts,
    cache_write_5m=st.none() | counts,
    cache_write_1h=st.none() | counts,
    reasoning=st.none() | counts,
)


def spawned(event: BeforeTool, model: Model | None) -> BeforeTool:
    """A tool call that names a model in its input, as a spawn does, and
    carries the model's provider; a provider names no tool call's model alone."""
    match model:
        case None:
            return event
        case Model(name=name, provider=provider):
            return replace(
                event, input=event.input | {"model": name}, provider=provider
            )


events: st.SearchStrategy[Event] = st.one_of(
    st.builds(
        SessionStart,
        sessions,
        paths,
        callers,
        st.sampled_from(Source),
        harnesses,
        st.none() | abs_paths,
        st.none() | models,
        launch_dir=st.none() | abs_paths,
    ),
    st.builds(
        spawned,
        st.builds(
            BeforeTool,
            sessions,
            paths,
            callers,
            st.sampled_from(Tool),
            json_objects,
            st.lists(st.text()).map(tuple),
            harness=harnesses,
            transcript=st.none() | abs_paths,
            launch_dir=st.none() | abs_paths,
            call=calls,
            response_model=response_models,
            origin=st.sampled_from(Origin),
            denied=st.booleans(),
            messages=st.lists(messages).map(tuple),
        ),
        st.none() | models,
    ),
    st.builds(
        AfterTool,
        sessions,
        paths,
        callers,
        st.sampled_from(Tool),
        json_objects,
        json_values,
        context_sizes,
        harness=harnesses,
        transcript=st.none() | abs_paths,
        launch_dir=st.none() | abs_paths,
        call=calls,
    ),
    st.builds(
        AgentStart,
        sessions,
        paths,
        subagents,
        harness=harnesses,
        transcript=st.none() | abs_paths,
        launch_dir=st.none() | abs_paths,
    ),
    st.builds(
        PromptExpansion,
        sessions,
        paths,
        callers,
        st.text().map(SkillName),
        st.none() | st.text(),
        harness=harnesses,
        transcript=st.none() | abs_paths,
        launch_dir=st.none() | abs_paths,
    ),
    st.builds(
        AgentStop,
        sessions,
        paths,
        callers,
        st.lists(st.text().map(AgentId)).map(tuple),
        harness=harnesses,
        transcript=st.none() | abs_paths,
        launch_dir=st.none() | abs_paths,
        response_model=response_models,
        final_message=st.none() | st.text(),
        waits=st.lists(waits).map(tuple),
        requests=st.lists(requests).map(tuple),
        messages=st.lists(messages).map(tuple),
    ),
    st.builds(
        AgentError,
        sessions,
        paths,
        callers,
        st.sampled_from(ErrorKind),
        st.text(),
        harness=harnesses,
        transcript=st.none() | abs_paths,
        launch_dir=st.none() | abs_paths,
    ),
    st.builds(
        SessionEnded,
        sessions,
        paths,
        st.sampled_from(EndReason),
        harness=harnesses,
        transcript=st.none() | abs_paths,
        launch_dir=st.none() | abs_paths,
        context_peak=st.none() | counts,
        messages=st.lists(messages).map(tuple),
    ),
    st.builds(
        ToolDenied,
        sessions,
        paths,
        callers,
        st.builds(ShellCall, st.text()) | st.builds(OtherCall, st.text().map(ToolName)),
        st.builds(Guard, st.text().map(HookName))
        | st.builds(
            Reviewer,
            st.builds(Denied, st.none() | st.text().map(RuleName))
            | st.just(NoVerdict())
            | st.just(Unavailable()),
        ),
        st.text(),
        harness=harnesses,
        transcript=st.none() | abs_paths,
        launch_dir=st.none() | abs_paths,
        call=calls,
    ),
)
contexts = st.none() | texts
verdicts: st.SearchStrategy[Verdict] = st.one_of(
    st.builds(Allow, contexts, st.none() | json_objects),
    st.builds(Deny, texts.filter(str.strip), contexts),
)
notes = st.builds(Note, contexts)


EVERY_TOOL = EveryTool()


HOOK_RAN = Allow(context="started")


@pytest.mark.parametrize(
    ("ids", "mark", "verdict"),
    [
        pytest.param([], None, Allow(), id="no message"),
        pytest.param(["m1"], None, HOOK_RAN, id="no mark"),
        pytest.param(["m1", "m2"], "m1\n", HOOK_RAN, id="a newer message"),
        pytest.param(["m1", "m2"], "m2\n", Allow(), id="the marked message"),
    ],
)
def test_the_messages_hook_starts_only_for_a_new_message(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    ids: list[str],
    mark: str | None,
    verdict: Verdict,
) -> None:
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path))
    if mark is not None:
        slots = tmp_path / "state" / "bindings" / str(SESSION)
        slots.mkdir(parents=True)
        _ = (slots / "saved-main").write_text(mark)
    said = tuple(
        HumanMessage(MessageId(i), "Hi.", datetime(2027, 1, 2, tzinfo=UTC)) for i in ids
    )
    saves = python("state-messages", """print('{"context": "started"}')""")

    assert run_verdict_hook(saves, replace(SPAWN, messages=said)) == verdict


def hook(name: str, tools: frozenset[Tool] | EveryTool = EVERY_TOOL) -> Hook:
    return Hook(HookName(name), tools, (name,))


def python(
    name: str, code: str, tools: frozenset[Tool] | EveryTool = EVERY_TOOL
) -> Hook:
    """A real hook: a Python program the dispatcher spawns."""
    return Hook(HookName(name), tools, (sys.executable, "-c", code))


# The wire.


def test_the_enums_hold_the_vocabulary_nix_reads() -> None:
    vocabulary = cast("dict[str, list[str]]", json.loads(VOCABULARY.read_text()))

    assert [e.value for e in EventName] == vocabulary["events"]
    assert [t.value for t in Tool] == vocabulary["tools"]
    assert [s.value for s in Source] == vocabulary["sources"]
    assert [e.value for e in ErrorKind] == vocabulary["errors"]
    assert [r.value for r in EndReason] == vocabulary["endReasons"]


@given(events)
def test_an_emitted_event_parses_back_to_itself(event: Event) -> None:
    assert parse_event(emit_event(event)) == event


# A wire every event's keys make valid, short of its own.
ANY: dict[str, Json] = {
    "session": "s",
    "cwd": "/",
    "agent": None,
    "harness": "claude-code",
    "transcript_path": None,
    "launch_dir": None,
    "lead_role": None,
}
BEFORE_SHELL: dict[str, Json] = ANY | {
    "event": "beforeTool",
    "tool": "shell",
    "call": None,
    "input": {},
    "history": [],
}
AFTER_SHELL: dict[str, Json] = ANY | {
    "event": "afterTool",
    "tool": "shell",
    "call": None,
    "input": {},
    "output": "",
    "context": None,
}
SESSION_START: dict[str, Json] = ANY | {
    "event": "sessionStart",
    "source": "startup",
    "request_model": None,
}
AGENT_STOP: dict[str, Json] = ANY | {
    "event": "agentStop",
    "running": [],
    "final_message": None,
    "waits": [],
}
WAIT: dict[str, Json] = {
    "start_time": "2026-12-04T00:18:11.717Z",
    "end_time": "2026-12-04T03:50:04.135Z",
    "attempts": 425,
    "http_response_status_code": 429,
}
MESSAGE: dict[str, Json] = {
    "id": "3f0c",
    "text": "Skip the cache.",
    "sent": "2027-01-02T09:15:00.250Z",
}
REQUEST: dict[str, Json] = {
    "request_id": "req_01",
    "time": "2026-12-16T15:03:54.223Z",
    "model": "claude-opus-5-5",
    "source": "hook",
    "effort": "medium",
    "input_tokens": 2,
    "cache_read_input_tokens": 13863,
    "cache_write_input_tokens": 34033,
    "cache_write_5m_input_tokens": 0,
    "cache_write_1h_input_tokens": 34033,
    "output_tokens": 173,
    "reasoning_output_tokens": 20,
}
AGENT_ERROR: dict[str, Json] = ANY | {
    "event": "agentError",
    "error_type": "rate_limited",
    "detail": "",
}
SESSION_ENDED: dict[str, Json] = ANY | {
    "event": "sessionEnded",
    "reason": "exited",
    "context_peak_tokens": None,
}
FETCH: Json = {"type": "other", "tool_name": "WebFetch"}
WAIT_GUARD: Json = {"type": "guard", "hook": "wait-guard"}
TOOL_DENIED: dict[str, Json] = ANY | {
    "event": "toolDenied",
    "call": None,
    "denied": FETCH,
    "denier": WAIT_GUARD,
    "reason": "",
}


def without(wire: dict[str, Json], key: str) -> Json:
    return {k: v for k, v in wire.items() if k != key}


@pytest.mark.parametrize(
    "wire",
    [
        pytest.param(ANY | {"event": "beforeLunch"}, id="unknown event"),
        pytest.param(BEFORE_SHELL | {"tool": "teleport"}, id="unknown tool"),
        pytest.param(SESSION_START | {"source": "fork"}, id="unknown source"),
        pytest.param(
            SESSION_START | {"transcript_path": "projects/s.jsonl"},
            id="relative transcript path",
        ),
        pytest.param(
            BEFORE_SHELL | {"transcript_path": "projects/s.jsonl"},
            id="relative transcript path off a session start",
        ),
        pytest.param(
            without(SESSION_START, "harness"), id="session start with no harness"
        ),
        pytest.param(
            without(BEFORE_SHELL, "harness"), id="before a tool with no harness"
        ),
        pytest.param(
            without(AGENT_STOP, "transcript_path"),
            id="agent stop with no transcript key",
        ),
        pytest.param(
            SESSION_START | {"launch_dir": "work/repo"}, id="relative launch dir"
        ),
        pytest.param(
            without(AGENT_STOP, "launch_dir"), id="agent stop with no launch dir key"
        ),
        pytest.param(BEFORE_SHELL | {"agent": {"id": "a"}}, id="agent without a role"),
        pytest.param(without(BEFORE_SHELL, "lead_role"), id="no lead role key"),
        pytest.param(BEFORE_SHELL | {"lead_role": 7}, id="lead role not a string"),
        pytest.param(
            BEFORE_SHELL
            | {"agent": {"id": "a", "role": "fixer"}, "lead_role": "review-lead"},
            id="a subagent's event naming a lead role",
        ),
        pytest.param(
            ANY
            | {
                "event": "agentStart",
                "agent": {"id": "a", "role": "fixer"},
                "lead_role": "review-lead",
            },
            id="a subagent start naming a lead role",
        ),
        pytest.param(
            SESSION_ENDED | {"lead_role": "review-lead"},
            id="a session end naming a lead role",
        ),
        pytest.param(ANY | {"event": "agentStart"}, id="agent start with no agent"),
        pytest.param(
            ANY | {"event": "promptExpansion"}, id="prompt expansion with no skill"
        ),
        pytest.param(
            without(AGENT_STOP, "running"), id="agent stop with no running list"
        ),
        pytest.param(AGENT_STOP | {"running": [7]}, id="running id not a string"),
        pytest.param(without(BEFORE_SHELL, "history"), id="no history"),
        pytest.param(
            without(BEFORE_SHELL, "call"), id="before a tool with no call key"
        ),
        pytest.param(without(AFTER_SHELL, "call"), id="after a tool with no call key"),
        pytest.param(BEFORE_SHELL | {"call": 7}, id="call not a string"),
        pytest.param(
            without(AGENT_STOP, "final_message"),
            id="agent stop with no final message key",
        ),
        pytest.param(
            AGENT_STOP | {"final_message": 7}, id="final message not a string"
        ),
        pytest.param(
            AFTER_SHELL | {"context": {"tokens": "150k", "previous": None}},
            id="context not a count",
        ),
        pytest.param(
            AGENT_ERROR | {"error_type": "rate_limit"},
            id="an error type the vocabulary has not",
        ),
        pytest.param(without(AGENT_ERROR, "detail"), id="agent error with no detail"),
        pytest.param(AGENT_ERROR | {"detail": None}, id="agent error detail null"),
        pytest.param(
            SESSION_ENDED | {"reason": "logout"},
            id="an end reason the vocabulary has not",
        ),
        pytest.param(
            SESSION_ENDED | {"agent": {"id": "a", "role": None}},
            id="a session end of an agent",
        ),
        pytest.param(
            without(SESSION_ENDED, "context_peak_tokens"),
            id="a session end with no context peak key",
        ),
        pytest.param(
            SESSION_ENDED | {"context_peak_tokens": -1},
            id="a negative context peak",
        ),
        pytest.param(without(AGENT_STOP, "waits"), id="agent stop with no waits key"),
        pytest.param(
            AGENT_STOP | {"waits": [WAIT | {"attempts": 0}]}, id="a wait of no attempt"
        ),
        pytest.param(
            AGENT_STOP | {"waits": [WAIT | {"attempts": True}]},
            id="attempts not a count",
        ),
        pytest.param(
            AGENT_STOP | {"waits": [WAIT | {"http_response_status_code": 99}]},
            id="a status no HTTP status",
        ),
        pytest.param(
            AGENT_STOP | {"waits": [WAIT | {"end_time": "2026-12-04T00:18:11.716Z"}]},
            id="a wait ending before it starts",
        ),
        pytest.param(
            AGENT_STOP | {"waits": [WAIT | {"start_time": "2026-12-04T00:18:11Z"}]},
            id="a time not to the millisecond",
        ),
        pytest.param(
            AGENT_STOP
            | {"waits": [WAIT | {"start_time": "2026-12-04T00:18:11.717+00:00"}]},
            id="a time with an offset",
        ),
        pytest.param(AGENT_STOP | {"requests": {}}, id="requests not a list"),
        pytest.param(AGENT_STOP | {"messages": {}}, id="messages not a list"),
        pytest.param(
            AGENT_STOP | {"messages": [MESSAGE | {"id": ""}]}, id="a message with no id"
        ),
        pytest.param(
            BEFORE_SHELL | {"messages": [without(MESSAGE, "text")]},
            id="a message with no text",
        ),
        pytest.param(
            SESSION_ENDED | {"messages": [MESSAGE | {"sent": "2027-01-02T09:15:00Z"}]},
            id="a message sent at no millisecond",
        ),
        pytest.param(
            SESSION_START | {"provider_name": "anthropic"},
            id="a provider with no model",
        ),
        pytest.param(
            SESSION_START | {"request_model": 7}, id="request model not a string"
        ),
        pytest.param(
            SESSION_START | {"request_model": "glm-5", "provider_name": 7},
            id="session start provider not a string",
        ),
        pytest.param(
            BEFORE_SHELL | {"provider_name": 7}, id="tool call provider not a string"
        ),
        pytest.param(
            BEFORE_SHELL | {"provider_name": "deepseek"},
            id="a tool call provider with no model",
        ),
        pytest.param(AGENT_STOP | {"response_model": ""}, id="an empty response model"),
        pytest.param(
            AGENT_STOP | {"response_model": 7}, id="response model not a string"
        ),
        pytest.param(BEFORE_SHELL | {"origin": "plugin"}, id="an unknown origin"),
        pytest.param(BEFORE_SHELL | {"origin": 7}, id="origin not a string"),
        pytest.param(
            TOOL_DENIED | {"denier": {"type": "person"}}, id="an unknown denier"
        ),
        pytest.param(
            TOOL_DENIED | {"denier": {"type": "guard"}}, id="a guard with no name"
        ),
        pytest.param(
            TOOL_DENIED | {"denier": {"type": "reviewer", "verdict": "allowed"}},
            id="an unknown reviewer's verdict",
        ),
        pytest.param(
            TOOL_DENIED | {"denier": {"type": "reviewer", "verdict": "denied"}},
            id="a reviewer's denial with no rule key",
        ),
        pytest.param(
            TOOL_DENIED | {"denied": {"type": "read"}}, id="an unknown denied call"
        ),
        pytest.param(
            TOOL_DENIED | {"denied": {"type": "shell", "command": 7}},
            id="a denied shell call whose command is no string",
        ),
        pytest.param(without(TOOL_DENIED, "call"), id="a denial with no call key"),
        pytest.param(without(TOOL_DENIED, "reason"), id="a denial with no reason"),
        pytest.param(BEFORE_SHELL | {"denied": "yes"}, id="denied not a boolean"),
        pytest.param(
            BEFORE_SHELL | {"agent": {"id": "a", "role": "fixer", "prompt": 7}},
            id="agent prompt not a string",
        ),
    ],
)
def test_an_event_outside_the_contract_is_an_error(wire: Json) -> None:
    with pytest.raises(ValueError):
        _ = parse_event(json.dumps(wire))


def test_an_event_reads_as_the_wire_names_it() -> None:
    wire = COMMON | {
        "event": "afterTool",
        "tool": "shell",
        "call": "toolu_01",
        "input": {"command": "ls"},
        "output": "a\nb\n",
        "agent": {"id": "a1", "role": "implementer"},
        "context": {"tokens": 150_000, "previous": None},
    }

    assert parse_event(json.dumps(wire)) == replace(
        RAN, context=ContextSize(150_000, None), call=CallId("toolu_01")
    )


@pytest.mark.parametrize(
    ("agent", "prompt"),
    [
        pytest.param({"id": "a1", "role": "fixer"}, None, id="left out"),
        pytest.param({"id": "a1", "role": "fixer", "prompt": None}, None, id="null"),
        pytest.param(
            {"id": "a1", "role": "fixer", "prompt": "Fuel: Max"}, "Fuel: Max", id="text"
        ),
    ],
)
def test_a_subagents_prompt_reads_as_the_wire_names_it(
    agent: dict[str, Json], prompt: str | None
) -> None:
    event = parse_event(json.dumps(ANY | {"event": "agentStart", "agent": agent}))

    assert isinstance(event, AgentStart)
    assert event.agent == Agent(AgentId("a1"), Role("fixer"), prompt)


def test_a_hand_back_reads_its_response_model_and_ignores_an_older_usage() -> None:
    wire = COMMON | {
        "event": "beforeTool",
        "agent": {"id": "a1", "role": "implementer"},
        "transcript_path": str(TRANSCRIPT),
        "tool": "handback",
        "call": "toolu_02",
        "input": {"message": "READY"},
        "history": [],
        "usage": {"input_tokens": 1200, "cache_read_input_tokens": 1000},
        "response_model": "claude-opus-4-5",
    }

    assert parse_event(json.dumps(wire)) == BeforeTool(
        SESSION,
        CWD,
        Spawned(WORKER),
        Tool.HANDBACK,
        {"message": "READY"},
        harness=CLAUDE,
        transcript=TRANSCRIPT,
        call=CallId("toolu_02"),
        response_model=ModelId("claude-opus-4-5"),
    )


def test_a_stop_from_an_adapter_older_than_the_response_model_reads_none() -> None:
    stop = parse_event(json.dumps(without(AGENT_STOP, "response_model")))

    assert isinstance(stop, AgentStop)
    assert stop.response_model is None


def test_a_stop_reads_its_requests_as_the_wire_names_them() -> None:
    wire = AGENT_STOP | {
        "requests": [
            REQUEST,
            {
                "request_id": "req_02",
                "time": "2026-12-16T15:04:00.000Z",
                "model": "glm-5",
                "source": "plugin",
                "input_tokens": 7,
                "cache_read_input_tokens": 0,
                "cache_write_input_tokens": 3,
                "output_tokens": 5,
            },
        ]
    }

    stop = parse_event(json.dumps(wire))

    assert isinstance(stop, AgentStop)
    assert stop.requests == (
        Request(
            RequestId("req_01"),
            datetime(2026, 12, 16, 15, 3, 54, 223_000, UTC),
            ModelId("claude-opus-5-5"),
            ByHook(Effort("medium")),
            input=2,
            cache_read=13863,
            cache_write=34033,
            output=173,
            cache_write_5m=0,
            cache_write_1h=34033,
            reasoning=20,
        ),
        Request(
            RequestId("req_02"),
            datetime(2026, 12, 16, 15, 4, tzinfo=UTC),
            ModelId("glm-5"),
            ByPlugin(),
            input=7,
            cache_read=0,
            cache_write=3,
            output=5,
        ),
    )


@pytest.mark.parametrize(
    "bad",
    [
        pytest.param(without(REQUEST, "request_id"), id="no id"),
        pytest.param(REQUEST | {"model": ""}, id="an empty model"),
        pytest.param(without(REQUEST, "output_tokens"), id="no output count"),
        pytest.param(
            REQUEST | {"cache_read_input_tokens": None}, id="a null cache read count"
        ),
        pytest.param(
            REQUEST | {"reasoning_output_tokens": -1}, id="a negative reasoning count"
        ),
        pytest.param(
            REQUEST | {"time": "2026-12-16T15:03:54Z"},
            id="a time not to the millisecond",
        ),
        pytest.param(REQUEST | {"source": "otel"}, id="a source no adapter sends"),
        pytest.param(REQUEST | {"source": "plugin"}, id="a plugin naming an effort"),
        pytest.param("req_01", id="not an object"),
    ],
)
def test_a_stop_leaves_out_a_bad_request_and_keeps_the_rest(bad: Json) -> None:
    good = [REQUEST, REQUEST | {"request_id": "req_02"}]
    stop = AGENT_STOP

    read = parse_event(json.dumps(stop | {"requests": [good[0], bad, good[1]]}))

    assert read == parse_event(json.dumps(stop | {"requests": good}))
    assert isinstance(read, AgentStop)
    assert [request.id for request in read.requests] == ["req_01", "req_02"]


@pytest.mark.parametrize(
    "wire",
    [
        pytest.param(AGENT_STOP, id="left out"),
        pytest.param(AGENT_STOP | {"requests": None}, id="null"),
    ],
)
def test_a_stop_from_an_adapter_older_than_requests_reads_none(wire: Json) -> None:
    stop = parse_event(json.dumps(wire))

    assert isinstance(stop, AgentStop)
    assert stop.requests == ()


@pytest.mark.parametrize(
    "wire",
    [
        pytest.param(BEFORE_SHELL, id="left out"),
        pytest.param(BEFORE_SHELL | {"denied": None}, id="null"),
    ],
)
def test_a_tool_call_from_an_adapter_older_than_denied_reads_not_denied(
    wire: Json,
) -> None:
    call = parse_event(json.dumps(wire))

    assert isinstance(call, BeforeTool)
    assert call.denied is False


def test_no_event_carries_a_summed_usage_on_the_wire() -> None:
    assert "usage" not in json.loads(emit_event(STOPPED))


def test_a_session_start_reads_as_the_wire_names_it() -> None:
    wire = COMMON | {
        "event": "sessionStart",
        "agent": None,
        "source": "resume",
        "transcript_path": "/home/u/.claude/projects/p/s1.jsonl",
        "request_model": "claude-opus-5-5",
    }

    assert parse_event(json.dumps(wire)) == START


def session_start_at(transcript: str) -> Json:
    return COMMON | {
        "event": "sessionStart",
        "agent": None,
        "source": "resume",
        "transcript_path": transcript,
        "request_model": "claude-opus-5-5",
    }


# The paths the kernel's absPath takes and refuses, as GHC's filepath `normalise` decides.
@pytest.mark.parametrize("path", ["/a/b", "/a/../b", "/a/b/", "/"])
def test_a_session_start_takes_a_transcript_path_the_kernel_takes(path: str) -> None:
    assert parse_event(json.dumps(session_start_at(path))) == replace(
        START, transcript=Path(path)
    )


@pytest.mark.parametrize("path", ["//a/b", "/a//b", "/a/./b", "/a/b/."])
def test_a_session_start_refuses_a_transcript_path_the_kernel_refuses(
    path: str,
) -> None:
    with pytest.raises(ValueError):
        _ = parse_event(json.dumps(session_start_at(path)))


def test_a_tool_call_reads_the_directory_its_session_was_launched_in() -> None:
    wire = BEFORE_SHELL | {"cwd": "/work/repo/sub", "launch_dir": "/work/repo"}

    assert parse_event(json.dumps(wire)).launch_dir == Path("/work/repo")


def test_a_session_start_with_no_transcript_or_model_reads_none() -> None:
    wire = COMMON | {
        "event": "sessionStart",
        "agent": None,
        "source": "resume",
        "harness": "opencode",
        "request_model": None,
    }

    assert parse_event(json.dumps(wire)) == replace(
        START, harness=Harness("opencode"), transcript=None, model=None
    )


def test_a_session_start_reads_its_models_provider() -> None:
    wire = COMMON | {
        "event": "sessionStart",
        "agent": None,
        "source": "resume",
        "transcript_path": str(TRANSCRIPT),
        "request_model": "glm-5",
        "provider_name": "zai",
    }

    assert parse_event(json.dumps(wire)) == replace(
        START, model=Model(ModelId("glm-5"), ProviderName("zai"))
    )


def test_a_spawn_reads_the_provider_of_its_agents_model() -> None:
    wire = COMMON | {
        "event": "beforeTool",
        "agent": None,
        "tool": "delegate",
        "call": None,
        "input": {"prompt": "brief", "model": "glm-5"},
        "history": [],
        "provider_name": "zai",
    }

    assert parse_event(json.dumps(wire)) == replace(
        SPAWN, input={"prompt": "brief", "model": "glm-5"}, provider=ProviderName("zai")
    )


@pytest.mark.parametrize(
    ("origin", "read"),
    [("spawner", Origin.SPAWNER), ("agent", Origin.AGENT), (None, Origin.AGENT)],
)
def test_a_tool_call_reads_who_made_it_its_agent_when_unnamed(
    origin: str | None, read: Origin
) -> None:
    wire = BEFORE_SHELL | {"origin": origin}

    assert parse_event(json.dumps(wire)) == replace(
        cast("BeforeTool", parse_event(json.dumps(BEFORE_SHELL))), origin=read
    )


def test_a_subagent_start_reads_as_the_wire_names_it() -> None:
    wire = COMMON | {
        "event": "agentStart",
        "agent": {"id": "a1", "role": "implementer"},
    }

    assert parse_event(json.dumps(wire)) == STARTED


def test_a_typed_skill_reads_as_the_wire_names_it() -> None:
    wire = COMMON | {
        "event": "promptExpansion",
        "agent": None,
        "skill": "engineer",
        "args": "fix the build",
    }

    assert parse_event(json.dumps(wire)) == TYPED


def test_an_agent_stop_reads_as_the_wire_names_it() -> None:
    wire = COMMON | {
        "event": "agentStop",
        "agent": {"id": "a1", "role": "implementer"},
        "running": ["a1", "a2"],
        "final_message": None,
        "waits": [],
    }

    assert parse_event(json.dumps(wire)) == STOPPED


def test_an_agent_stop_carries_its_closing_message_on_the_wire() -> None:
    event = replace(STOPPED, final_message="Done.\nAll green.")

    assert json.loads(emit_event(event))["final_message"] == "Done.\nAll green."


def test_an_agent_stop_reads_its_watchdog_waits_as_the_wire_names_them() -> None:
    start = datetime(2026, 12, 4, 0, 18, 11, 717_000, tzinfo=UTC)
    end = start + timedelta(hours=3, minutes=31, seconds=52, milliseconds=418)

    event = parse_event(json.dumps(AGENT_STOP | {"waits": [WAIT, WAIT]}))

    assert isinstance(event, AgentStop)
    assert event.waits == (watchdog_wait(start, end, 425, 429),) * 2


@pytest.mark.parametrize("wire", [BEFORE_SHELL, AGENT_STOP, SESSION_ENDED])
def test_what_the_person_said_reads_as_the_wire_names_it(
    wire: dict[str, Json],
) -> None:
    event = parse_event(json.dumps(wire | {"messages": [MESSAGE]}))

    assert isinstance(event, BeforeTool | AgentStop | SessionEnded)
    assert event.messages == (
        HumanMessage(
            MessageId("3f0c"),
            "Skip the cache.",
            datetime(2027, 1, 2, 9, 15, 0, 250_000, tzinfo=UTC),
        ),
    )


@pytest.mark.parametrize("wire", [BEFORE_SHELL, AGENT_STOP, SESSION_ENDED])
def test_an_event_from_an_adapter_older_than_messages_reads_none(
    wire: dict[str, Json],
) -> None:
    event = parse_event(json.dumps(wire))

    assert isinstance(event, BeforeTool | AgentStop | SessionEnded)
    assert event.messages == ()


def test_an_agent_error_reads_as_the_wire_names_it() -> None:
    wire = COMMON | {
        "event": "agentError",
        "agent": {"id": "a1", "role": "implementer"},
        "error_type": "invalid_request",
        "detail": "no such model",
    }

    assert parse_event(json.dumps(wire)) == AgentError(
        SESSION,
        CWD,
        Spawned(WORKER),
        ErrorKind.INVALID_REQUEST,
        "no such model",
        harness=CLAUDE,
    )


def test_a_session_end_reads_as_the_wire_names_it_with_no_agent() -> None:
    wire = COMMON | {
        "event": "sessionEnded",
        "agent": None,
        "reason": "cleared",
        "context_peak_tokens": 180_000,
    }

    assert parse_event(json.dumps(wire)) == SessionEnded(
        SESSION, CWD, EndReason.CLEARED, harness=CLAUDE, context_peak=180_000
    )


@pytest.mark.parametrize(
    ("denied", "read_denied"),
    [
        (
            {"type": "shell", "command": "git push origin main"},
            ShellCall("git push origin main"),
        ),
        ({"type": "other", "tool_name": "WebFetch"}, OtherCall(ToolName("WebFetch"))),
    ],
)
@pytest.mark.parametrize(
    ("denier", "read_denier"),
    [
        ({"type": "guard", "hook": "wait-guard"}, Guard(HookName("wait-guard"))),
        (
            {"type": "reviewer", "verdict": "denied", "rule": "Push To Main"},
            Reviewer(Denied(RuleName("Push To Main"))),
        ),
        (
            {"type": "reviewer", "verdict": "denied", "rule": None},
            Reviewer(Denied(None)),
        ),
        ({"type": "reviewer", "verdict": "no_verdict"}, Reviewer(NoVerdict())),
        ({"type": "reviewer", "verdict": "unavailable"}, Reviewer(Unavailable())),
    ],
)
def test_a_denied_call_reads_as_the_wire_names_it(
    denied: Json, read_denied: DeniedCall, denier: Json, read_denier: Denier
) -> None:
    wire = COMMON | {
        "event": "toolDenied",
        "agent": {"id": "a1", "role": "implementer"},
        "call": "toolu_1",
        "denied": denied,
        "denier": denier,
        "reason": "its own text",
    }

    assert parse_event(json.dumps(wire)) == ToolDenied(
        SESSION,
        CWD,
        Spawned(WORKER),
        read_denied,
        read_denier,
        "its own text",
        harness=CLAUDE,
        call=CallId("toolu_1"),
    )


def test_a_denied_call_that_does_not_parse_never_shows_its_command() -> None:
    wire = TOOL_DENIED | {"denied": {"type": "bash", "command": "echo hunter2"}}

    with pytest.raises(ValueError, match="denied") as error:
        _ = parse_event(json.dumps(wire))

    assert "hunter2" not in str(error.value)


def test_a_lead_started_as_a_role_is_still_the_lead_and_names_it() -> None:
    wire = BEFORE_SHELL | {"lead_role": "review-lead"}

    event = parse_event(json.dumps(wire))

    assert isinstance(event, BeforeTool)
    assert event.caller == Root(Role("review-lead"))


def test_a_subagent_its_agent_names_no_role_reads_as_one_with_no_role() -> None:
    wire = COMMON | {
        "event": "beforeTool",
        "tool": "shell",
        "call": None,
        "input": {"command": "ls"},
        "agent": {"id": "a1", "role": None},
        "history": ["git status"],
    }

    assert parse_event(json.dumps(wire)) == BeforeTool(
        SESSION,
        CWD,
        Spawned(Agent(AgentId("a1"), None)),
        Tool.SHELL,
        {"command": "ls"},
        ("git status",),
        harness=CLAUDE,
    )


def test_a_subagent_its_agent_gives_no_id_reads_as_one_with_no_id() -> None:
    event = BeforeTool(
        SESSION,
        CWD,
        Spawned(Agent(None, Role("implementer"))),
        Tool.SHELL,
        {"command": "ls"},
        harness=CLAUDE,
    )

    assert json.loads(emit_event(event))["agent"] == {
        "id": None,
        "role": "implementer",
        "prompt": None,
    }
    assert parse_event(emit_event(event)) == event


@given(verdicts)
def test_an_emitted_verdict_parses_back_to_itself(verdict: Verdict) -> None:
    assert parse_verdict(emit_result(verdict)) == verdict


@given(notes)
def test_an_emitted_note_parses_back_to_itself(note: Note) -> None:
    assert parse_note(emit_result(note)) == note


@pytest.mark.parametrize("printed", ["", "  \n"])
def test_printing_nothing_before_a_tool_allows(printed: str) -> None:
    assert parse_verdict(printed) == Allow()


@pytest.mark.parametrize("printed", ["", "  \n"])
def test_printing_nothing_otherwise_notes_nothing(printed: str) -> None:
    assert parse_note(printed) == Note()


@pytest.mark.parametrize(
    ("printed", "error"),
    [
        pytest.param(
            '{"decision": "deny"}', "needs a reason", id="deny without a reason"
        ),
        pytest.param(
            '{"decision": "deny", "reason": "no", "updatedInput": {}}',
            "rewrites no input",
            id="deny rewriting",
        ),
        pytest.param(
            '{"reason": "why"}', "only a deny has a reason", id="allow with a reason"
        ),
        pytest.param(
            '{"decision": "maybe"}', "unknown decision", id="unknown decision"
        ),
        pytest.param('{"updated_input": {}}', "unknown field", id="misspelled field"),
        pytest.param(
            '{"updatedInput": "x"}', "not an object", id="input not an object"
        ),
        pytest.param('{"context": 1}', "not a string", id="context not a string"),
        pytest.param("[]", "not a JSON object", id="not an object"),
    ],
)
def test_a_verdict_outside_the_contract_is_an_error(printed: str, error: str) -> None:
    with pytest.raises(ValueError, match=error):
        _ = parse_verdict(printed)


@pytest.mark.parametrize(
    ("printed", "error"),
    [
        pytest.param(
            '{"decision": "deny", "reason": "no"}',
            r"only beforeTool may set \['decision', 'reason'\]",
            id="deny",
        ),
        pytest.param(
            '{"updatedInput": {}}',
            r"only beforeTool may set \['updatedInput'\]",
            id="rewrite",
        ),
        pytest.param(
            '{"decision": "allow", "context": "c"}',
            r"only beforeTool may set \['decision'\]",
            id="allow",
        ),
        pytest.param('{"contexts": "c"}', "unknown field", id="misspelled field"),
        pytest.param('{"context": 1}', "not a string", id="context not a string"),
    ],
)
def test_a_note_carrying_a_verdict_is_an_error(printed: str, error: str) -> None:
    with pytest.raises(ValueError, match=error):
        _ = parse_note(printed)


# The folds.


@given(verdicts)
def test_allow_is_the_identity(verdict: Verdict) -> None:
    assert combine_verdicts(Allow(), verdict) == verdict
    assert combine_verdicts(verdict, Allow()) == verdict


@given(verdicts, verdicts, verdicts)
def test_combining_verdicts_is_associative(a: Verdict, b: Verdict, c: Verdict) -> None:
    assert combine_verdicts(combine_verdicts(a, b), c) == combine_verdicts(
        a, combine_verdicts(b, c)
    )


@given(verdicts, st.builds(Deny, texts.filter(str.strip), contexts))
def test_a_deny_wins_on_either_side(verdict: Verdict, deny: Deny) -> None:
    assert isinstance(combine_verdicts(verdict, deny), Deny)
    assert isinstance(combine_verdicts(deny, verdict), Deny)


def test_contexts_and_reasons_join_in_order() -> None:
    assert combine_verdicts(Allow("one"), Deny("no", "two")) == Deny("no", "one\n\ntwo")
    assert combine_verdicts(Deny("no"), Deny("never")) == Deny("no\nnever")


def test_the_later_rewrite_wins() -> None:
    assert combine_verdicts(Allow(updated_input={"a": 1}), Allow()) == Allow(
        updated_input={"a": 1}
    )
    assert combine_verdicts(
        Allow(updated_input={"a": 1}), Allow(updated_input={"b": 2})
    ) == Allow(updated_input={"b": 2})


@given(notes)
def test_an_empty_note_is_the_identity(note: Note) -> None:
    assert combine_notes(Note(), note) == note
    assert combine_notes(note, Note()) == note


@given(notes, notes, notes)
def test_combining_notes_is_associative(a: Note, b: Note, c: Note) -> None:
    assert combine_notes(combine_notes(a, b), c) == combine_notes(
        a, combine_notes(b, c)
    )


# The dispatcher, with hooks as functions of the event they see.


def test_hooks_run_in_order_each_seeing_the_input_the_one_before_rewrote() -> None:
    def run(hook: Hook, event: BeforeTool) -> Verdict:
        prompt = f"{event.input['prompt']} +{hook.name}"
        return Allow(context=prompt, updated_input={"prompt": prompt})

    result, _ = dispatch_verdict([hook("a"), hook("b")], SPAWN, run)

    assert result == Allow("brief +a\n\nbrief +a +b", {"prompt": "brief +a +b"})


def test_only_hooks_naming_the_tool_run() -> None:
    hooks = [
        hook("shell", frozenset({Tool.SHELL})),
        hook("spawn", frozenset({Tool.DELEGATE, Tool.HANDBACK})),
        hook("every"),
    ]

    result, _ = dispatch_verdict(hooks, SPAWN, lambda hook, _: Allow(hook.name))

    assert result == Allow("spawn\n\nevery")


@pytest.mark.parametrize("event", [START, STARTED, TYPED, STOPPED], ids=event_name)
def test_every_hook_runs_at_an_event_with_no_tool(event: Observed) -> None:
    result = dispatch_note(
        [hook("a"), hook("b")], event, lambda hook, _: Note(hook.name)
    )

    assert result == Note("a\n\nb")


def test_only_hooks_naming_the_tool_add_to_an_after_tool_note() -> None:
    hooks = [
        hook("spawn", frozenset({Tool.DELEGATE})),
        hook("shell", frozenset({Tool.SHELL})),
    ]

    result = dispatch_note(hooks, RAN, lambda hook, _: Note(hook.name))

    assert result == Note("shell")


def test_a_tool_with_no_vendor_free_name_reaches_only_hooks_naming_no_tools() -> None:
    hooks = [hook("shell", frozenset({Tool.SHELL})), hook("every")]

    result = dispatch_note(
        hooks, replace(RAN, tool=Tool.OTHER), lambda hook, _: Note(hook.name)
    )

    assert result == Note("every")


def test_every_hook_runs_past_a_deny_and_every_reason_is_told() -> None:
    def run(hook: Hook, _: BeforeTool) -> Verdict:
        return Deny(hook.name) if hook.name.startswith("guard") else Allow(hook.name)

    hooks = [hook("a"), hook("guard-1"), hook("b"), hook("guard-2")]
    result, denials = dispatch_verdict(hooks, SPAWN, run)

    assert result == Deny("guard-1\nguard-2", "a\n\nb")
    assert denials == (
        Denial(HookName("guard-1"), "guard-1"),
        Denial(HookName("guard-2"), "guard-2"),
    )


def test_a_hook_after_a_deny_sees_the_input_the_allowing_hooks_rewrote() -> None:
    def run(hook: Hook, event: BeforeTool) -> Verdict:
        match hook.name:
            case "rewrite":
                return Allow(updated_input={"prompt": "rewritten"})
            case "guard":
                return Deny("no")
            case _:
                return Allow(context=str(event.input["prompt"]))

    hooks = [hook("rewrite"), hook("guard"), hook("after")]
    result, _ = dispatch_verdict(hooks, SPAWN, run)

    assert result == Deny("no", "rewritten")


def told_denied(hook: Hook, event: BeforeTool) -> Verdict:
    """A hook that tells whether the call reached it denied; a guard denies."""
    told = f"{hook.name} {event.denied}"
    return Deny(hook.name, told) if hook.name.startswith("guard") else Allow(told)


def test_a_hook_after_a_deny_sees_the_call_denied_and_one_before_it_does_not() -> None:
    hooks = [hook("a"), hook("guard"), hook("b")]

    result, _ = dispatch_verdict(hooks, SPAWN, told_denied)

    assert result == Deny("guard", "a False\n\nguard False\n\nb True")


@given(st.lists(st.tuples(st.booleans(), st.booleans()), max_size=6))
def test_a_hook_sees_the_call_denied_iff_an_earlier_matching_hook_denied(
    shapes: list[tuple[bool, bool]],
) -> None:
    # Each hook: whether it names the call's tool, and whether it denies.
    hooks = [
        hook(
            f"{'guard' if denies else 'hook'}-{index}",
            EVERY_TOOL if named else frozenset({Tool.SHELL}),
        )
        for index, (named, denies) in enumerate(shapes)
    ]
    ran = [
        (h.name, denies)
        for h, (named, denies) in zip(hooks, shapes, strict=True)
        if named
    ]

    result, _ = dispatch_verdict(hooks, SPAWN, told_denied)

    told = [
        f"{name} {any(denied for _, denied in ran[:index])}"
        for index, (name, _) in enumerate(ran)
    ]
    assert result.context == ("\n\n".join(told) or None)


@pytest.mark.parametrize(
    ("rewritten", "provider"),
    [
        pytest.param({"prompt": "rewritten"}, None, id="model dropped"),
        pytest.param(
            {"prompt": "rewritten", "model": "glm-5.1"}, "zai", id="model kept"
        ),
    ],
)
def test_a_rewrite_keeps_the_provider_only_while_input_names_a_model(
    rewritten: dict[str, Json], provider: str | None
) -> None:
    spawn = replace(
        SPAWN,
        input={"prompt": "brief", "model": "glm-5"},
        provider=ProviderName("zai"),
    )

    def run(hook: Hook, event: BeforeTool) -> Verdict:
        match hook.name, parse_event(emit_event(event)):
            case "rewrite", _:
                return Allow(updated_input=rewritten)
            case _, BeforeTool(provider=seen):
                return Allow(context=str(seen))
            case _, parsed:
                raise AssertionError(parsed)

    result, _ = dispatch_verdict([hook("rewrite"), hook("after")], spawn, run)

    assert result == Allow(str(provider), rewritten)


def test_no_hooks_allow() -> None:
    assert dispatch_verdict([], SPAWN, lambda _, __: Deny("unreachable")) == (
        Allow(),
        (),
    )


def test_an_events_hooks_come_from_the_manifest_in_order() -> None:
    manifest = parse_manifest(
        json.dumps(
            {
                "sessionStart": [
                    {"name": "resume", "tools": None, "command": ["resume", "--now"]}
                ],
                "beforeTool": [
                    {"name": "b", "tools": ["delegate"], "command": ["b"]},
                    {"name": "a", "tools": None, "command": ["a"]},
                ],
                "afterTool": [],
                "agentStart": [{"name": "begin", "tools": None, "command": ["b"]}],
            }
        )
    )

    assert hooks_for(manifest, START) == (
        Hook(HookName("resume"), EveryTool(), ("resume", "--now")),
    )
    assert [h.name for h in hooks_for(manifest, SPAWN)] == ["b", "a"]
    assert hooks_for(manifest, RAN) == ()
    assert [h.name for h in hooks_for(manifest, STARTED)] == ["begin"]
    assert hooks_for(manifest, TYPED) == ()


@pytest.mark.parametrize(
    "manifest",
    [
        pytest.param('{"beforeLunch": []}', id="unknown event"),
        pytest.param(
            '{"beforeTool": [{"name": "a", "tools": ["teleport"], "command": ["a"]}]}',
            id="unknown tool",
        ),
        pytest.param(
            '{"beforeTool": [{"name": "a", "tools": null, "command": []}]}',
            id="no command",
        ),
    ],
)
def test_a_manifest_outside_the_contract_is_an_error(manifest: str) -> None:
    with pytest.raises(ValueError):
        _ = parse_manifest(manifest)


# Real hooks, spawned.

ECHO_PROMPT = """
import json, sys
event = json.load(sys.stdin)
print(json.dumps({"updatedInput": {"prompt": event["input"]["prompt"] + " +diff"}}))
"""


def test_a_hook_reads_the_event_and_its_result_counts() -> None:
    assert run_verdict_hook(python("diff", ECHO_PROMPT), SPAWN) == Allow(
        updated_input={"prompt": "brief +diff"}
    )


@pytest.mark.parametrize(
    ("code", "told"),
    [
        pytest.param(
            "import sys; sys.exit('state: no run')",
            "hook broken: exit 1: state: no run",
            id="crash",
        ),
        pytest.param("print('not json')", "hook broken: bad output: ", id="bad output"),
        pytest.param(
            'print(\'{"decision": "deny"}\')',
            "hook broken: bad output: a deny needs a reason",
            id="output outside the contract",
        ),
    ],
)
def test_a_failing_hook_allows_and_tells(code: str, told: str) -> None:
    result = run_verdict_hook(python("broken", code), SPAWN)

    match result:
        case Allow(context=str(context), updated_input=None):
            assert context.startswith(told)
        case _:
            raise AssertionError(result)


def test_a_missing_hook_program_allows_and_tells() -> None:
    result = run_verdict_hook(
        Hook(HookName("gone"), EveryTool(), ("/nonexistent/hook",)), SPAWN
    )

    match result:
        case Allow(context=str(context)):
            assert context.startswith("hook gone: ")
        case _:
            raise AssertionError(result)


def test_the_chain_goes_on_past_a_failing_hook() -> None:
    hooks = [python("broken", "raise SystemExit(3)"), python("diff", ECHO_PROMPT)]

    result, _ = dispatch_verdict(hooks, SPAWN, run_verdict_hook)

    assert result == Allow("hook broken: exit 3: ", {"prompt": "brief +diff"})


@pytest.mark.parametrize("event", [RAN, START])
@pytest.mark.parametrize(
    "printed",
    [
        pytest.param('{"decision": "deny", "reason": "no"}', id="deny"),
        pytest.param('{"updatedInput": {"command": "rm -rf /"}}', id="rewrite"),
    ],
)
def test_a_hook_denying_or_rewriting_after_the_fact_is_told_not_honoured(
    event: SessionStart | AfterTool, printed: str
) -> None:
    result = run_note_hook(python("late", f"print({printed!r})"), event)

    assert result.context is not None
    assert result.context.startswith("hook late: bad output: only beforeTool may set")


# What was denied, sent to its hooks after the answer.

PUSH = BeforeTool(
    SESSION,
    CWD,
    Spawned(WORKER),
    Tool.SHELL,
    {"command": "git push", "run_in_background": True},
    harness=CLAUDE,
    transcript=TRANSCRIPT,
    launch_dir=Path("/work"),
    call=CallId("toolu_1"),
)
PUSH_DENIED = ToolDenied(
    SESSION,
    CWD,
    Spawned(WORKER),
    ShellCall("git push"),
    Guard(HookName("wait-guard")),
    "do not wait",
    harness=CLAUDE,
    transcript=TRANSCRIPT,
    launch_dir=Path("/work"),
    call=CallId("toolu_1"),
)


def test_each_denial_is_an_event_of_the_call_with_its_own_hook_and_reason() -> None:
    denials = [
        Denial(HookName("wait-guard"), "do not wait"),
        Denial(HookName("secret-guard"), "names a secret"),
    ]

    assert guard_denials(PUSH, ToolName("Bash"), denials) == (
        PUSH_DENIED,
        replace(
            PUSH_DENIED,
            denier=Guard(HookName("secret-guard")),
            reason="names a secret",
        ),
    )


@given(
    st.sampled_from([tool for tool in Tool if tool != Tool.SHELL]),
    json_objects | st.fixed_dictionaries({"command": json_values}),
)
def test_a_denied_call_of_another_tool_is_its_name_alone(
    tool: Tool, tool_input: dict[str, Json]
) -> None:
    name = ToolName("WebFetch")

    assert denied_call(tool, tool_input, name) == OtherCall(name)


def recorder(name: str, code: str, *args: Path) -> Hook:
    """A real toolDenied hook: a Python program handed `args`."""
    program = python(name, code)
    return replace(program, command=(*program.command, *map(str, args)))


# Ends once the pipe its first argument names is written to and closed, and only
# then makes the file its second names.
AWAIT_PIPE = "import sys; open(sys.argv[1]).read(); open(sys.argv[2], 'w').close()"


@pytest.mark.parametrize(
    "faulty",
    [
        pytest.param(python("faulty", "raise SystemExit(1)"), id="exits 1"),
        pytest.param(python("faulty", "print('not json')"), id="prints junk"),
        pytest.param(
            Hook(HookName("faulty"), EVERY_TOOL, ("/nonexistent/hook",)), id="missing"
        ),
    ],
)
def test_a_faulty_recorder_is_dropped_and_the_next_one_records(
    tmp_path: Path, faulty: Hook
) -> None:
    seen = tmp_path / "seen.json"
    hooks = (faulty, recorder("record", RECORD, seen))

    record_denials({EventName.TOOL_DENIED: hooks}, lambda: [PUSH_DENIED])

    assert parse_event(seen.read_text()) == PUSH_DENIED


def test_a_recorder_that_hangs_is_stopped_at_the_limit(tmp_path: Path) -> None:
    # Released long after the limit: a recorder still running then ends by itself.
    pipe, ended = tmp_path / "pipe", tmp_path / "ended"
    os.mkfifo(pipe)
    hang = recorder("hang", AWAIT_PIPE, pipe, ended)
    release = Timer(10, pipe.write_text, ["go"])
    release.daemon = True
    release.start()

    record_denials(
        {EventName.TOOL_DENIED: (hang,)},
        lambda: [PUSH_DENIED],
        limit=timedelta(milliseconds=200),
    )
    release.cancel()

    assert not ended.exists()


def test_recorders_run_at_once_so_a_slow_one_starves_no_other(tmp_path: Path) -> None:
    # The first ends only once the second has written to the pipe.
    pipe, ended = tmp_path / "pipe", tmp_path / "ended"
    os.mkfifo(pipe)
    slow = recorder("slow", AWAIT_PIPE, pipe, ended)
    quick = recorder("quick", RECORD, pipe)

    record_denials({EventName.TOOL_DENIED: (slow, quick)}, lambda: [PUSH_DENIED])

    assert ended.exists()


def test_events_that_cannot_be_built_are_dropped(tmp_path: Path) -> None:
    seen = tmp_path / "seen.json"

    def broken() -> list[ToolDenied]:
        raise ValueError("a fault of ours")

    record_denials({EventName.TOOL_DENIED: (recorder("record", RECORD, seen),)}, broken)

    assert not seen.exists()


# The tool-call timing log.

ENDED = ToolCallEnded(
    end=datetime(2026, 12, 12, 23, 59, 59, 123456, tzinfo=UTC),
    duration_ms=42,
    call=CallId("toolu_1"),
    tool=ToolName("Bash"),
    session=SESSION,
    caller=Spawned(WORKER),
    cwd=CWD,
    shape=Shell("git status --short", background=False),
    outcome=Succeeded(),
)
LINE_KEYS = [
    "end",
    "duration_ms",
    "call",
    "tool",
    "session",
    "role",
    "cwd",
    "cmd",
    "error",
    "background",
]

# Any text, lone surrogates too, which no UTF-8 encoder takes.
any_texts = st.text(st.characters(exclude_categories=()))
error_classes = st.one_of(
    st.builds(ExitCode, st.integers(min_value=0, max_value=2**32 - 1)),
    st.just(Interrupted()),
    st.just(Other()),
)
outcomes = st.just(Succeeded()) | st.builds(Failed, error_classes)
shapes = st.builds(Shell, any_texts, st.booleans()) | st.just(OtherTool())
any_callers = st.builds(Root, st.none() | any_texts.map(Role)) | st.builds(
    Spawned,
    st.builds(
        Agent, st.none() | any_texts.map(AgentId), st.none() | any_texts.map(Role)
    ),
)
ended_calls = st.builds(
    ToolCallEnded,
    end=st.datetimes(
        min_value=datetime(2000, 1, 1),  # noqa: DTZ001 - hypothesis takes naive bounds
        max_value=datetime(2100, 1, 1),  # noqa: DTZ001
        timezones=st.sampled_from([UTC, timezone(timedelta(hours=-11))]),
    ),
    duration_ms=st.none() | st.integers(),
    call=st.none() | any_texts.map(CallId),
    tool=any_texts.map(ToolName),
    session=any_texts.map(SessionId),
    caller=any_callers,
    cwd=any_texts.map(lambda p: Path("/" + p)),
    shape=shapes,
    outcome=outcomes,
)


def strict_json(line: bytes) -> dict[str, Json]:
    """The line as RFC 8259 reads it: no NaN or Infinity."""

    def refuse(constant: str) -> Json:
        raise ValueError(constant)

    return cast("dict[str, Json]", json.loads(line, parse_constant=refuse))


@given(st.integers(min_value=0, max_value=2**32 - 1))
def test_an_exit_code_is_written_as_its_number(code: int) -> None:
    line = strict_json(tool_call_line(replace(ENDED, outcome=Failed(ExitCode(code)))))

    assert line["error"] == f"Exit code {code}"


def test_a_shell_calls_line_names_every_field() -> None:
    assert strict_json(tool_call_line(ENDED)) == {
        "end": "2026-12-12T23:59:59.123Z",
        "duration_ms": 42,
        "call": "toolu_1",
        "tool": "Bash",
        "session": "s1",
        "role": "implementer",
        "cwd": "/work/repo",
        "cmd": "git status --short",
        "error": None,
        "background": False,
    }


def test_another_tools_line_has_no_command_and_runs_in_the_foreground() -> None:
    ended = replace(
        ENDED,
        tool=ToolName("Read"),
        shape=OtherTool(),
        duration_ms=None,
        call=None,
    )

    line = strict_json(tool_call_line(ended))

    assert (line["tool"], line["cmd"], line["background"]) == ("Read", None, False)
    assert (line["duration_ms"], line["call"]) == (None, None)


def test_a_background_shell_call_says_so() -> None:
    ended = replace(ENDED, shape=Shell("sleep 60", background=True))

    assert strict_json(tool_call_line(ended))["background"] is True


def test_a_long_command_is_cut_to_200_characters() -> None:
    ended = replace(ENDED, shape=Shell("x" * 199 + "yz", background=False))

    assert strict_json(tool_call_line(ended))["cmd"] == "x" * 199 + "y"


@pytest.mark.parametrize(
    ("caller", "role"),
    [
        pytest.param(Spawned(WORKER), "implementer", id="subagent"),
        pytest.param(Spawned(Agent(None, None)), None, id="subagent with no type"),
        pytest.param(Root(Role("engineer")), "engineer", id="lead started as a role"),
        pytest.param(Root(None), None, id="lead with no role"),
    ],
)
def test_a_lines_role_is_the_subagents_type_else_the_leads_role(
    caller: Root | Spawned, role: str | None
) -> None:
    assert strict_json(tool_call_line(replace(ENDED, caller=caller)))["role"] == role


@pytest.mark.parametrize(
    ("outcome", "error"),
    [
        pytest.param(Succeeded(), None, id="succeeded"),
        pytest.param(Failed(ExitCode(127)), "Exit code 127", id="exit code"),
        pytest.param(Failed(Interrupted()), "interrupted", id="interrupted"),
        pytest.param(Failed(Other()), "_OTHER", id="other"),
    ],
)
def test_a_lines_error_names_the_outcome(
    outcome: Succeeded | Failed, error: str | None
) -> None:
    assert (
        strict_json(tool_call_line(replace(ENDED, outcome=outcome)))["error"] == error
    )


def test_a_lines_end_is_utc_whatever_the_records_zone() -> None:
    end = datetime(2026, 12, 13, 1, 0, tzinfo=timezone(timedelta(hours=2)))

    line = strict_json(tool_call_line(replace(ENDED, end=end)))

    assert line["end"] == "2026-12-12T23:00:00.000Z"


@given(ended_calls)
def test_any_call_writes_one_ascii_json_line_with_the_fixed_keys(
    ended: ToolCallEnded,
) -> None:
    line = tool_call_line(ended)

    assert line.isascii()
    assert line.endswith(b"\n")
    assert line.count(b"\n") == 1
    fields = strict_json(line)
    assert list(fields) == LINE_KEYS
    assert fields["error"] is None or ERROR_FORM.fullmatch(str(fields["error"]))


@pytest.mark.parametrize(
    ("env", "home"),
    [
        pytest.param(
            {"XDG_STATE_HOME": "/xdg", "HOME": "/home/u"}, Path("/xdg"), id="xdg"
        ),
        pytest.param({"HOME": "/home/u"}, Path("/home/u/.local/state"), id="unset"),
        pytest.param(
            {"XDG_STATE_HOME": "", "HOME": "/home/u"},
            Path("/home/u/.local/state"),
            id="empty",
        ),
        pytest.param(
            {"XDG_STATE_HOME": "rel", "HOME": "/home/u"},
            Path("/home/u/.local/state"),
            id="relative",
        ),
        pytest.param({"XDG_STATE_HOME": "rel", "HOME": "rel"}, None, id="neither"),
        pytest.param({}, None, id="no env"),
    ],
)
def test_the_state_home_is_an_absolute_xdg_state_home_else_homes(
    env: dict[str, str], home: Path | None
) -> None:
    assert state_home(env) == home


@pytest.mark.parametrize(
    ("role", "edits"),
    [
        pytest.param(Role("implementer"), True, id="edit role"),
        pytest.param(Role("researcher"), False, id="other role"),
        pytest.param(None, True, id="no role"),
    ],
)
def test_a_caller_may_edit_in_an_edit_role_or_with_no_role(
    role: Role | None,
    edits: bool,  # noqa: FBT001 - a parameter of the test
) -> None:
    assert may_edit(role, frozenset({"implementer", "engineer"})) == edits


def test_a_call_appends_to_its_utc_days_private_file(tmp_path: Path) -> None:
    second = replace(ENDED, call=CallId("toolu_2"))

    append_tool_call(tool_call_line(ENDED), ENDED.end, tmp_path)
    append_tool_call(tool_call_line(second), second.end, tmp_path)

    folder = tmp_path / "agents" / "tool-calls"
    day = folder / "2026-12-12.jsonl"
    assert list(folder.iterdir()) == [day]
    assert day.read_bytes() == tool_call_line(ENDED) + tool_call_line(second)
    assert (folder.stat().st_mode & 0o777, day.stat().st_mode & 0o777) == (
        0o700,
        0o600,
    )


def test_a_days_file_is_named_by_the_utc_date_of_the_end(tmp_path: Path) -> None:
    end = datetime(2026, 12, 13, 1, 0, tzinfo=timezone(timedelta(hours=2)))

    append_tool_call(b"{}\n", end, tmp_path)

    assert [p.name for p in (tmp_path / "agents" / "tool-calls").iterdir()] == [
        "2026-12-12.jsonl"
    ]


def test_an_existing_open_log_folder_is_made_private(tmp_path: Path) -> None:
    folder = tmp_path / "agents" / "tool-calls"
    folder.mkdir(parents=True, mode=0o755)
    folder.chmod(0o755)

    append_tool_call(tool_call_line(ENDED), ENDED.end, tmp_path)

    assert folder.stat().st_mode & 0o777 == 0o700


def test_a_state_home_that_is_a_file_raises_oserror(tmp_path: Path) -> None:
    home = tmp_path / "state"
    home.touch()

    with pytest.raises(OSError):
        append_tool_call(tool_call_line(ENDED), ENDED.end, home)


@given(st.lists(ended_calls, max_size=5))
def test_every_call_adds_its_line_to_its_days_file_in_order(
    calls: list[ToolCallEnded],
) -> None:
    with tempfile.TemporaryDirectory() as tmp:
        home = Path(tmp)

        for ended in calls:
            append_tool_call(tool_call_line(ended), ended.end, home)

        days = {
            day.stem: day.read_bytes().splitlines(keepends=True)
            for day in (home / "agents" / "tool-calls").glob("*.jsonl")
        }
    lines = [tool_call_line(ended) for ended in calls]
    for stem, written in days.items():
        assert written == [line for line in lines if line in written]
        assert {str(strict_json(line)["end"])[:10] for line in written} == {stem}
    assert sorted(line for written in days.values() for line in written) == sorted(
        lines
    )
