"""agent-hook-opencode: the plugin's envelope in, the neutral events to the
hooks, their folded result back as what the plugin does."""

import contextlib
import json
import os
import subprocess
import sys
from collections.abc import Sequence
from datetime import UTC, datetime
from pathlib import Path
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
    ByPlugin,
    CallId,
    ContextSize,
    Deny,
    ErrorKind,
    Event,
    Harness,
    Json,
    JsonObject,
    Model,
    ModelId,
    Origin,
    ProviderName,
    Request,
    RequestId,
    Role,
    Root,
    SessionId,
    SessionStart,
    Source,
    Spawned,
    Tool,
    Verdict,
    emit_event,
    parse_event,
)
from hypothesis import given
from hypothesis import strategies as st
from json_strategies import json_objects, json_values
from opencode_adapter import (
    HARNESS,
    Judged,
    model_ref,
    parse_opencode,
    parse_tools,
    verdict_to_opencode,
)
from plugin_envelopes import (
    CALL,
    CHILD,
    CWD,
    LEAD,
    after,
    assistant,
    before,
    call_tokens,
    ended,
    envelope,
    handed_back,
    in_child,
    model_of,
    spawned,
)

# The built adapters, and the tool tables they are deployed with.
ADAPTER = os.environ["AGENT_HOOK_OPENCODE"]
TOOLS_FILE = os.environ["AGENT_HOOK_OPENCODE_TOOLS"]
CLAUDE_ADAPTER = os.environ["AGENT_HOOK_CLAUDE"]
CLAUDE_TOOLS_FILE = os.environ["AGENT_HOOK_CLAUDE_TOOLS"]

TOOLS = parse_tools(Path(TOOLS_FILE).read_text())

SESSION = SessionId(LEAD)
WORKER = Agent(AgentId(CHILD), Role("implementer"))
# The agent the lead's envelopes name: OpenCode's default one.
BUILD = Role("build")
BUILD_LEAD = Root(BUILD)
CALLED = CallId(CALL)
# How the answer to a lead's shell call sets its root session.
EXPORT = f"export STATE_SESSION={LEAD}; "


# ---- Envelopes, as the plugin sends them --------------------------------------------


def message(
    *, first: bool = False, created: bool = True, model: Json = None
) -> JsonObject:
    return envelope("message", first=first, created=created, model=model)


def idle(running: Sequence[str] = (), messages: Sequence[Json] = ()) -> JsonObject:
    return envelope("idle", running=[*running], messages=[*messages])


def failed(error: Json) -> JsonObject:
    return envelope("failed", error=error)


def judged(payload: JsonObject) -> Judged:
    match parse_opencode(payload, TOOLS):
        case Judged() as asked:
            return asked
        case other:
            pytest.fail(f"not a call to judge: {other!r}")


def called(payload: JsonObject) -> BeforeTool:
    """The call a before envelope asks the hooks to judge."""
    return judged(payload).event


# A spawn in OpenCode's argument names, and as the hooks read it.
SPAWN_ARGS: JsonObject = {
    "description": "Implement slice 1",
    "prompt": "Fuel: Max",
    "agent": "implementer",
}
SPAWN_INPUT: JsonObject = {
    "description": "Implement slice 1",
    "prompt": "Fuel: Max",
    "subagent_type": "implementer",
}


# ---- The tool table ------------------------------------------------------------------


def test_the_deployed_table_names_each_opencode_tool_once() -> None:
    assert TOOLS == {
        "shell": Tool.SHELL,
        "read": Tool.READ,
        "edit": Tool.EDIT,
        "patch": Tool.EDIT,
        "write": Tool.WRITE,
        "webfetch": Tool.WEB,
        "websearch": Tool.WEB,
        "subagent": Tool.DELEGATE,
        "skill": Tool.SKILL,
    }


@pytest.mark.parametrize(
    "table",
    [
        "[]",
        '{"shell": ["shell"]}',
        '{"nope": {"tools": ["x"]}}',
        '{"shell": {"tools": "shell"}}',
    ],
)
def test_a_table_not_of_codegen_tools_shape_is_refused(table: str) -> None:
    with pytest.raises(ValueError):
        _ = parse_tools(table)


# ---- A tool call to judge ------------------------------------------------------------


@pytest.mark.parametrize(
    ("tool", "args", "neutral", "named"),
    [
        (
            "read",
            {"path": "/work/repo/a.py", "offset": 10, "limit": 50},
            Tool.READ,
            {"file_path": "/work/repo/a.py", "offset": 10, "limit": 50},
        ),
        (
            "edit",
            {"path": "a.py", "oldString": "x", "newString": "y", "replaceAll": True},
            Tool.EDIT,
            {
                "file_path": "a.py",
                "old_string": "x",
                "new_string": "y",
                "replace_all": True,
            },
        ),
        (
            "write",
            {"path": "a.py", "content": "x"},
            Tool.WRITE,
            {"file_path": "a.py", "content": "x"},
        ),
        ("skill", {"id": "engineer"}, Tool.SKILL, {"skill": "engineer"}),
        (
            "shell",
            {"command": "npm run dev", "background": True},
            Tool.SHELL,
            {"command": "npm run dev", "run_in_background": True},
        ),
        (
            "subagent",
            SPAWN_ARGS,
            Tool.DELEGATE,
            SPAWN_INPUT | {"run_in_background": True},
        ),
        ("webfetch", {"url": "https://x.dev"}, Tool.WEB, {"url": "https://x.dev"}),
        ("glob", {"pattern": "*.py"}, Tool.OTHER, {"pattern": "*.py"}),
    ],
)
def test_a_tool_call_takes_its_vendor_free_name_and_claude_shaped_input(
    tool: str, args: JsonObject, neutral: Tool, named: JsonObject
) -> None:
    assert called(before(tool, args)) == BeforeTool(
        SESSION,
        CWD,
        BUILD_LEAD,
        neutral,
        named,
        harness=HARNESS,
        call=CALLED,
    )


def test_a_shell_call_carries_the_sessions_earlier_commands() -> None:
    payload = before("shell", {"command": "gh run view 7"}, ["ls", "gh run view 7"])

    assert called(payload) == BeforeTool(
        SESSION,
        CWD,
        BUILD_LEAD,
        Tool.SHELL,
        {"command": "gh run view 7"},
        ("ls", "gh run view 7"),
        harness=HARNESS,
        call=CALLED,
    )


def test_any_other_call_carries_no_history() -> None:
    assert called(before("read", {"path": "a"}, ["ls"])).history == ()


@pytest.mark.parametrize(
    ("workdir", "cwd"),
    [("sub/dir", CWD / "sub/dir"), ("/elsewhere", Path("/elsewhere"))],
)
def test_a_shell_call_runs_in_its_workdir(workdir: str, cwd: Path) -> None:
    assert called(before("shell", {"command": "ls", "workdir": workdir})).cwd == cwd


def test_a_child_sessions_call_is_its_agents_in_the_root_session() -> None:
    event = called(in_child(before("shell", {"command": "ls"})))

    assert (event.session, event.caller) == (SESSION, Spawned(WORKER))


def test_a_child_whose_agent_is_not_yet_known_has_no_role() -> None:
    event = called(in_child(before("shell", {"command": "ls"}), None))

    assert event.caller == Spawned(Agent(AgentId(CHILD), None))


def test_a_lead_run_as_a_role_is_still_the_lead_and_names_it() -> None:
    payload = before("shell", {"command": "ls"}) | {"agent": "review-lead"}

    assert called(payload).caller == Root(Role("review-lead"))


def test_a_tool_call_and_its_result_name_opencodes_call_id() -> None:
    asked = called(before("read", {"path": "a"}, call="call_7"))
    ran = parse_opencode(after("read", {"path": "a"}, "x", call="call_7"), TOOLS)

    match asked, ran:
        case BeforeTool(call=before_call), (AfterTool(call=after_call),):
            assert (before_call, after_call) == (CallId("call_7"), CallId("call_7"))
        case other:
            pytest.fail(f"not a call and its result: {other!r}")


# ---- A spawn: who makes it and its model ------------------------------------------------

LEAD_MODEL = model_of("anthropic", "claude-opus-5-5")


def spawn_model(payload: JsonObject) -> tuple[Json, str | None]:
    """The model a spawn names, as the kernel reads it, and its provider."""
    event = called(payload)
    return event.input.get("model"), event.provider


def test_a_spawn_names_its_agents_configured_model_and_provider() -> None:
    payload = before(
        "subagent",
        SPAWN_ARGS,
        model=LEAD_MODEL,
        agent_models={"implementer": model_of("zai", "glm-5")},
    )

    assert spawn_model(payload) == ("glm-5", "zai")


def test_a_spawn_of_an_agent_with_no_model_names_the_spawners() -> None:
    payload = before(
        "subagent",
        SPAWN_ARGS,
        model=LEAD_MODEL,
        agent_models={"reviewer": model_of("zai", "glm-5")},
    )

    assert spawn_model(payload) == ("claude-opus-5-5", "anthropic")


def test_a_spawn_with_no_model_known_names_none() -> None:
    assert spawn_model(before("subagent", SPAWN_ARGS)) == (None, None)


def test_a_spawns_own_model_argument_is_hidden_from_the_hooks() -> None:
    assert spawn_model(before("subagent", SPAWN_ARGS | {"model": "zai/glm-5"})) == (
        None,
        None,
    )


def test_a_model_id_holding_a_slash_keeps_it() -> None:
    payload = before(
        "subagent",
        SPAWN_ARGS,
        agent_models={"implementer": model_of("openrouter", "anthropic/claude-x")},
    )

    assert spawn_model(payload) == ("anthropic/claude-x", "openrouter")


def test_any_other_call_names_no_model() -> None:
    payload = before(
        "read",
        {"path": "a"},
        model=LEAD_MODEL,
        agent_models={"build": model_of("zai", "glm-5")},
    )

    assert spawn_model(payload) == (None, None)


@given(st.text(min_size=1), st.text(min_size=1), st.none() | st.text())
def test_a_model_ref_names_its_provider_and_bare_id_whatever_its_variant(
    provider: str, model: str, variant: str | None
) -> None:
    ref = model_of(provider, model) | ({} if variant is None else {"variant": variant})

    assert model_ref(ref) == Model(ModelId(model), ProviderName(provider))


@pytest.mark.parametrize(
    "ref",
    [
        "zai/glm-5",
        7,
        {"modelID": "glm-5"},
        {"providerID": "zai"},
        {"providerID": "", "id": "glm-5"},
        {"providerID": "zai", "id": ""},
    ],
)
def test_a_model_not_as_opencode_names_one_is_refused(ref: Json) -> None:
    with pytest.raises(ValueError):
        _ = model_ref(ref)


def spawn_origin(payload: JsonObject) -> Origin:
    """Who made a call, as the kernel reads it."""
    return called(payload).origin


def test_the_spawners_envelope_reaches_the_kernel_as_the_spawners_call() -> None:
    payload = before("subagent", SPAWN_ARGS) | {"origin": "spawner"}

    assert spawn_origin(payload) == Origin.SPAWNER


def test_a_call_whose_args_claim_the_spawner_is_the_agents_own() -> None:
    args = SPAWN_ARGS | {"origin": "spawner"}

    assert spawn_origin(before("subagent", args)) == Origin.AGENT


def test_the_spawners_spawn_waits_on_its_child() -> None:
    payload = before("subagent", SPAWN_ARGS) | {"origin": "spawner"}

    assert called(payload).input == SPAWN_INPUT | {"run_in_background": False}


def test_a_subagents_own_spawn_waits_on_its_child() -> None:
    payload = in_child(before("subagent", SPAWN_ARGS))

    assert called(payload).input == SPAWN_INPUT | {"run_in_background": False}


def test_a_rewritten_spawn_hands_back_the_agents_own_model_not_the_adapters() -> None:
    asked = judged(before("subagent", SPAWN_ARGS | {"model": "zai/glm-5"}))
    rewritten = SPAWN_INPUT | {
        "model": "glm-4",
        "prompt": "Fuel: Low",
        "run_in_background": True,
    }

    told = verdict_to_opencode(Allow(None, rewritten), asked)

    assert told == {"args": SPAWN_ARGS | {"prompt": "Fuel: Low", "model": "zai/glm-5"}}


def test_a_rewritten_spawn_with_no_own_model_hands_back_none() -> None:
    asked = judged(before("subagent", SPAWN_ARGS))
    rewritten = SPAWN_INPUT | {"model": "glm-4", "prompt": "Fuel: Low"}

    told = verdict_to_opencode(Allow(None, rewritten), asked)

    assert told == {"args": SPAWN_ARGS | {"prompt": "Fuel: Low"}}


# ---- A shell call sets the root session ------------------------------------------------


def test_a_shell_call_is_answered_with_its_command_setting_the_root_session() -> None:
    asked = judged(before("shell", {"command": "ls", "timeout": 5}))

    assert verdict_to_opencode(Allow(), asked) == {
        "args": {"command": EXPORT + "ls", "timeout": 5}
    }


def test_a_child_shell_call_sets_its_root_session_not_its_own() -> None:
    asked = judged(in_child(before("shell", {"command": "ls"})))

    assert verdict_to_opencode(Allow(), asked) == {"args": {"command": EXPORT + "ls"}}


def test_a_root_session_id_is_quoted_for_the_shell() -> None:
    payload = before("shell", {"command": "ls"}) | {
        "sessionID": "ses x'y",
        "rootID": "ses x'y",
    }

    told = verdict_to_opencode(Allow(), judged(payload))

    assert told == {"args": {"command": "export STATE_SESSION='ses x'\"'\"'y'; ls"}}


def test_a_rewritten_shell_call_sets_the_root_session_on_the_hooks_command() -> None:
    asked = judged(before("shell", {"command": "ls"}))

    told = verdict_to_opencode(Allow("noted", {"command": "ls -a"}), asked)

    assert told == {"args": {"command": EXPORT + "ls -a"}, "context": "noted"}


def test_a_background_shell_call_is_answered_in_opencodes_names() -> None:
    asked = judged(before("shell", {"command": "ls", "background": True}))

    assert verdict_to_opencode(Allow(), asked) == {
        "args": {"command": EXPORT + "ls", "background": True}
    }


def test_a_rewritten_background_shell_call_is_answered_in_opencodes_names() -> None:
    asked = judged(before("shell", {"command": "ls"}))

    told = verdict_to_opencode(
        Allow(None, {"command": "ls -a", "run_in_background": True}), asked
    )

    assert told == {"args": {"command": EXPORT + "ls -a", "background": True}}


def test_a_denied_shell_call_is_only_denied() -> None:
    asked = judged(before("shell", {"command": "ls"}))

    assert verdict_to_opencode(Deny("no"), asked) == {"deny": "no"}


def test_a_shell_calls_result_reaches_the_hooks_without_the_session_set() -> None:
    payload = after("shell", {"command": EXPORT + "ls"}, "a.py")

    match parse_opencode(payload, TOOLS):
        case (AfterTool(input=ran),):
            assert ran == {"command": "ls"}
        case other:
            pytest.fail(f"not one afterTool: {other!r}")


# ---- A tool that ran -----------------------------------------------------------------


def test_a_shell_result_is_its_stdout_with_the_context_size() -> None:
    payload = after(
        "shell",
        {"command": "state init --task t1"},
        "run 0a1b2c3d\n",
        [
            assistant("msg_1", call_tokens(298_000)),
            assistant("msg_2", call_tokens(300_500)),
        ],
    )

    assert parse_opencode(payload, TOOLS) == (
        AfterTool(
            SESSION,
            CWD,
            BUILD_LEAD,
            Tool.SHELL,
            {"command": "state init --task t1"},
            {"stdout": "run 0a1b2c3d\n"},
            ContextSize(300_500, 298_000),
            harness=HARNESS,
            call=CALLED,
        ),
    )


def test_another_tools_result_is_opencodes_own() -> None:
    payload = after("glob", {"pattern": "*"}, "a.py")

    assert parse_opencode(payload, TOOLS) == (
        AfterTool(
            SESSION,
            CWD,
            BUILD_LEAD,
            Tool.OTHER,
            {"pattern": "*"},
            {"content": [{"type": "text", "text": "a.py"}], "metadata": {}},
            harness=HARNESS,
            call=CALLED,
        ),
    )


def test_a_spawns_result_binds_the_child_it_started() -> None:
    assert parse_opencode(spawned(SPAWN_ARGS), TOOLS) == (
        AfterTool(
            SESSION,
            CWD,
            BUILD_LEAD,
            Tool.DELEGATE,
            SPAWN_INPUT | {"run_in_background": True},
            {"agentId": CHILD},
            harness=HARNESS,
            call=CALLED,
        ),
    )


def test_a_failed_call_ran_nothing_the_hooks_follow() -> None:
    payload = after("read", {"path": "a"}, "x") | {"status": "error", "result": None}

    assert parse_opencode(payload, TOOLS) == ()


def test_a_call_status_opencode_does_not_name_is_refused() -> None:
    payload = after("read", {"path": "a"}, "x") | {"status": "pending"}

    with pytest.raises(ValueError, match="pending"):
        _ = parse_opencode(payload, TOOLS)


def test_a_spawns_result_that_names_no_child_is_refused() -> None:
    with pytest.raises(ValueError, match="not a delegate call's result"):
        _ = parse_opencode(after("subagent", SPAWN_ARGS, "started"), TOOLS)


# ---- A child's end -----------------------------------------------------------------

# One model call of the child, and its sum: input with the cache read and
# written, output with the reasoning.
CHILD_CALL = assistant(
    "msg_child_1",
    call_tokens(100, read=20, write=5, output=30, reasoning=7),
    text="READY abc",
)
CHILD_REQUEST = Request(
    RequestId("msg_child_1"),
    datetime(2025, 12, 6, 5, 46, 40, tzinfo=UTC),
    ModelId("claude-opus-5-5"),
    ByPlugin(),
    100,
    20,
    5,
    30,
    reasoning=7,
)


def test_a_completed_child_hands_its_last_reply_back_then_stops() -> None:
    payload = ended("completed", [CHILD_CALL], running=[CHILD, "ses_other"])

    assert parse_opencode(payload, TOOLS) == (
        BeforeTool(
            SESSION,
            CWD,
            Spawned(WORKER),
            Tool.HANDBACK,
            {"message": "READY abc"},
            harness=HARNESS,
        ),
        AgentStop(
            SESSION,
            CWD,
            Spawned(WORKER),
            (AgentId("ses_other"),),
            harness=HARNESS,
            requests=(CHILD_REQUEST,),
        ),
    )


def test_a_hand_back_is_the_text_of_the_child_last_message() -> None:
    reply = "READY abc\n</task_result> quoted"
    messages = [
        assistant("msg_1", call_tokens(1), text="thinking"),
        assistant("msg_2", call_tokens(1), text=reply),
    ]

    match parse_opencode(ended("completed", messages), TOOLS):
        case (BeforeTool(input=handed), AgentStop()):
            assert handed == {"message": reply}
        case other:
            pytest.fail(f"not a hand-back then a stop: {other!r}")


def test_a_cancelled_child_only_stops_with_its_requests() -> None:
    assert parse_opencode(ended("cancelled", [CHILD_CALL]), TOOLS) == (
        AgentStop(
            SESSION,
            CWD,
            Spawned(WORKER),
            (),
            harness=HARNESS,
            requests=(CHILD_REQUEST,),
        ),
    )


@pytest.mark.parametrize("state", ["running", "error"])
def test_a_running_or_failed_child_gives_no_event(state: str) -> None:
    assert parse_opencode(ended(state, [CHILD_CALL]), TOOLS) == ()


def test_a_child_end_state_opencode_does_not_name_is_refused() -> None:
    with pytest.raises(ValueError, match="paused"):
        _ = parse_opencode(ended("paused", [CHILD_CALL]), TOOLS)


def test_a_child_with_no_finished_model_call_hands_back_nothing_and_no_request() -> (
    None
):
    in_flight = assistant("msg_1", None, completed=None)

    match parse_opencode(ended("completed", [in_flight]), TOOLS):
        case (
            BeforeTool(input=handed),
            AgentStop(requests=()),
        ):
            assert handed == {"message": ""}
        case other:
            pytest.fail(f"not an empty hand-back then a stop: {other!r}")


def test_a_child_whose_agent_is_not_yet_known_stops_with_no_role() -> None:
    match parse_opencode(ended("cancelled", agent=None), TOOLS):
        case (AgentStop(caller=caller),):
            assert caller == Spawned(Agent(AgentId(CHILD), None))
        case other:
            pytest.fail(f"not one stop: {other!r}")


# ---- Requests: one per finished model call ----------------------------------------------


def lead_requests(messages: Sequence[Json]) -> tuple[Request, ...]:
    match parse_opencode(idle(messages=messages), TOOLS):
        case (AgentStop(requests=requests),):
            return requests
        case other:
            pytest.fail(f"not one stop: {other!r}")


def test_a_finished_message_is_a_request_keyed_by_its_id_with_opencodes_counts() -> (
    None
):
    message_tokens = call_tokens(11, read=22, write=33, output=44, reasoning=55)

    assert lead_requests([assistant("msg_a", message_tokens)]) == (
        Request(
            RequestId("msg_a"),
            datetime(2025, 12, 6, 5, 46, 40, tzinfo=UTC),
            ModelId("claude-opus-5-5"),
            ByPlugin(),
            11,
            22,
            33,
            44,
            reasoning=55,
        ),
    )


def test_a_message_in_flight_or_failed_is_no_request() -> None:
    messages = [
        assistant("msg_done", call_tokens(1)),
        assistant("msg_in_flight", call_tokens(1), completed=None),
        assistant("msg_failed", None),
    ]

    assert [request.id for request in lead_requests(messages)] == ["msg_done"]


def test_a_request_names_the_bare_model_id_its_message_ran_on() -> None:
    message_model = model_of("zai", "glm-5") | {"variant": "high"}

    (request,) = lead_requests(
        [assistant("msg_a", call_tokens(1), model=message_model)]
    )

    assert request.model == ModelId("glm-5")


def test_a_request_is_logged_at_its_messages_completion_to_the_millisecond() -> None:
    (request,) = lead_requests(
        [assistant("msg_a", call_tokens(1), completed=1_765_000_000_123)]
    )

    assert request.time == datetime(2025, 12, 6, 5, 46, 40, 123_000, tzinfo=UTC)


def test_a_request_reaches_the_hooks_from_the_plugin_with_no_effort() -> None:
    stop = parse_opencode(idle(messages=[assistant("msg_a", call_tokens(1))]), TOOLS)

    match stop:
        case (AgentStop() as event,):
            wire = cast("JsonObject", json.loads(emit_event(event)))
            (request,) = cast("list[JsonObject]", wire["requests"])
            assert (request["source"], request["effort"]) == ("plugin", None)
        case other:
            pytest.fail(f"not one stop: {other!r}")


# ---- Messages, commands, stops, failures -------------------------------------------


@pytest.mark.parametrize(
    ("created", "source"), [(True, Source.STARTUP), (False, Source.RESUME)]
)
def test_the_leads_first_message_starts_an_opencode_session_with_no_transcript(
    created: bool,  # noqa: FBT001 - a parameter of the test
    source: Source,
) -> None:
    assert parse_opencode(message(first=True, created=created), TOOLS) == (
        SessionStart(
            SESSION,
            CWD,
            BUILD_LEAD,
            source,
            Harness("opencode"),
            None,
            None,
        ),
    )


def test_the_leads_first_message_starts_the_session_on_the_model_it_asks_for() -> None:
    asked = model_of("zai", "glm-5") | {"variant": "high"}

    assert parse_opencode(message(first=True, model=asked), TOOLS) == (
        SessionStart(
            SESSION,
            CWD,
            BUILD_LEAD,
            Source.STARTUP,
            HARNESS,
            None,
            Model(ModelId("glm-5"), ProviderName("zai")),
        ),
    )


@pytest.mark.parametrize("created", [True, False])
def test_a_child_sessions_first_message_starts_the_agent(
    created: bool,  # noqa: FBT001 - a parameter of the test
) -> None:
    payload = in_child(message(first=True, created=created))

    assert parse_opencode(payload, TOOLS) == (
        AgentStart(SESSION, CWD, WORKER, harness=HARNESS),
    )


def test_a_later_message_starts_nothing() -> None:
    assert parse_opencode(message(first=False, created=False), TOOLS) == ()


def test_the_root_going_idle_stops_the_lead_with_its_running_children() -> None:
    assert parse_opencode(idle([CHILD]), TOOLS) == (
        AgentStop(SESSION, CWD, BUILD_LEAD, (AgentId(CHILD),), harness=HARNESS),
    )


def test_the_leads_stop_names_its_requests() -> None:
    assert parse_opencode(idle(messages=[CHILD_CALL]), TOOLS) == (
        AgentStop(
            SESSION, CWD, BUILD_LEAD, (), harness=HARNESS, requests=(CHILD_REQUEST,)
        ),
    )


def test_a_child_going_idle_stops_nothing() -> None:
    assert parse_opencode(in_child(idle(messages=[CHILD_CALL])), TOOLS) == ()


@pytest.mark.parametrize(
    ("error", "kind", "detail"),
    [
        (
            {"type": "provider.rate-limit", "message": "slow down"},
            ErrorKind.RATE_LIMITED,
            "slow down",
        ),
        (
            {"type": "provider.auth", "message": "no key"},
            ErrorKind.AUTH_FAILED,
            "no key",
        ),
        ({"type": "provider.quota"}, ErrorKind.ACCOUNT_BLOCKED, ""),
        ({"type": "output-limit", "message": "long"}, ErrorKind.OUTPUT_LIMIT, "long"),
        ({"type": "provider.new-kind", "message": "?"}, ErrorKind.UNKNOWN, "?"),
        (None, ErrorKind.UNKNOWN, ""),
    ],
)
def test_a_failed_execution_is_an_agent_error_of_its_kind(
    error: Json, kind: ErrorKind, detail: str
) -> None:
    assert parse_opencode(failed(error), TOOLS) == (
        AgentError(SESSION, CWD, BUILD_LEAD, kind, detail, harness=HARNESS),
    )


def test_a_child_failed_execution_is_the_child_agent_error() -> None:
    match parse_opencode(in_child(failed({"type": "provider.internal"})), TOOLS):
        case (AgentError(caller=caller, kind=kind),):
            assert (caller, kind) == (Spawned(WORKER), ErrorKind.SERVER_ERROR)
        case other:
            pytest.fail(f"not one agentError: {other!r}")


# ---- A model call's context --------------------------------------------------------


def context_of(messages: Sequence[Json]) -> ContextSize | None:
    match parse_opencode(after("glob", {}, "x", messages), TOOLS):
        case (AfterTool(context=context),):
            return context
        case other:
            pytest.fail(f"not one afterTool: {other!r}")


def test_the_context_is_the_newest_calls_input_and_cache_after_the_one_before() -> None:
    messages = [
        assistant("msg_1", call_tokens(9)),
        assistant("msg_2", call_tokens(100, read=20, write=3, output=50)),
        assistant("msg_3", call_tokens(200, read=40, write=5, output=60)),
    ]

    assert context_of(messages) == ContextSize(245, 123)


def test_a_message_not_yet_finished_is_skipped() -> None:
    messages = [
        assistant("msg_1", call_tokens(100)),
        assistant("msg_2", call_tokens(200)),
        assistant("msg_3", None, completed=None),
    ]

    assert context_of(messages) == ContextSize(200, 100)


@pytest.mark.parametrize(
    ("messages", "context"),
    [
        ([], None),
        ([assistant("msg_1", None, completed=None)], None),
        ([assistant("msg_1", call_tokens(100))], ContextSize(100, None)),
    ],
)
def test_a_session_with_fewer_than_two_finished_calls_has_less_context(
    messages: list[Json], context: ContextSize | None
) -> None:
    assert context_of(messages) == context


# ---- patch, OpenCode's edit on gpt- models -----------------------------------------


def patch(*lines: str) -> JsonObject:
    return {"patchText": "\n".join(["*** Begin Patch", *lines, "*** End Patch"])}


@pytest.mark.parametrize(
    "lines",
    [
        ["*** Add File: notes.md", "+*** Delete File: other.md"],
        ["*** Update File: notes.md", "@@", "-a", "+b"],
        ["*** Delete File:notes.md"],
        [
            "*** Update File: notes.md",
            "@@",
            " *** Add File: other.md",
            "*** Update File: notes.md",
        ],
    ],
)
def test_a_patch_of_one_file_is_an_edit_of_it(lines: list[str]) -> None:
    args = patch(*lines)

    assert called(before("patch", args)) == BeforeTool(
        SESSION,
        CWD,
        BUILD_LEAD,
        Tool.EDIT,
        args | {"file_path": "notes.md"},
        harness=HARNESS,
        call=CALLED,
    )


@pytest.mark.parametrize(
    "lines",
    [
        ["*** Add File: a.md", "+x", "*** Delete File: b.md"],
        ["*** Update File: a.md", "*** Move to: b.md", "@@", "-a", "+b"],
        [],
    ],
)
def test_a_patch_of_several_files_or_none_is_an_edit_of_no_one_file(
    lines: list[str],
) -> None:
    args = patch(*lines)

    assert called(before("patch", args)) == BeforeTool(
        SESSION,
        CWD,
        BUILD_LEAD,
        Tool.EDIT,
        args,
        harness=HARNESS,
        call=CALLED,
    )


# ---- Envelopes it cannot read ---------------------------------------------------------


@pytest.mark.parametrize(
    "payload",
    [
        [],
        {
            k: v
            for k, v in before("shell", {"command": "ls"}).items()
            if k != "directory"
        },
        envelope("halt", running=[]),
        in_child(idle()) | {"agent": 3},
        {k: v for k, v in in_child(idle()).items() if k != "agent"},
        message() | {"first": "yes"},
        message() | {"created": None},
        message() | {"model": {"modelID": "glm-5"}},
        before("shell", {"command": "ls"}) | {"history": [3]},
        before("shell", {"command": "ls"}) | {"callID": None},
        before("shell", {"command": "ls"}) | {"model": "zai/glm-5"},
        {k: v for k, v in before("read", {}).items() if k != "agentModels"},
        before("subagent", SPAWN_ARGS, agent_models={"implementer": "zai/glm-5"}),
        after("shell", {"command": "ls"}, "x", [{"input": "many"}]),
        after(
            "shell",
            {"command": "ls"},
            "x",
            [assistant("msg_1", call_tokens(1) | {"cache": {}})],
        ),
        after(
            "shell",
            {"command": "ls"},
            "x",
            [assistant("msg_1", call_tokens(1)) | {"model": None}],
        ),
        ended("completed", [assistant("msg_1", {"input": 1})]),
        ended("paused"),
        ended("completed") | {"metadata": {"source": "user", "childID": CHILD}},
        envelope("failed"),
    ],
)
def test_an_envelope_it_cannot_read_is_refused(payload: Json) -> None:
    with pytest.raises(ValueError):
        _ = parse_opencode(payload, TOOLS)


# ---- What the plugin does -------------------------------------------------------------


@pytest.mark.parametrize(
    ("verdict", "output"),
    [
        (Allow(), {}),
        (Allow("note"), {"context": "note"}),
        (Deny("no"), {"deny": "no"}),
        (Deny("no", "see the docs"), {"deny": "no\n\nsee the docs"}),
        (
            Allow(None, {"file_path": "b.py", "limit": 20}),
            {"args": {"path": "b.py", "limit": 20}},
        ),
    ],
)
def test_a_verdict_becomes_what_the_plugin_does(
    verdict: Verdict, output: JsonObject
) -> None:
    assert (
        verdict_to_opencode(verdict, judged(before("read", {"path": "a.py"}))) == output
    )


# ---- Properties -------------------------------------------------------------------------

tool_names = st.sampled_from(sorted(TOOLS)) | st.text()
ids = st.text(min_size=1)
counts = st.integers(min_value=0)
# Epoch ms up to 2100.
completions = st.integers(min_value=0, max_value=4_102_444_800_000)
models = st.builds(model_of, ids, ids)
# Each token kind drawn on its own.
message_tokens = st.builds(call_tokens, counts, counts, counts, counts, counts)
finished_messages = st.builds(
    assistant, ids, message_tokens, completions, models, st.none() | st.text()
)
# A message in flight (no completion) or failed (no tokens).
unfinished_messages = st.builds(
    assistant, ids, st.none(), completions, models
) | st.builds(assistant, ids, message_tokens, st.none(), models)
any_messages = st.lists(finished_messages | unfinished_messages, max_size=4)


@st.composite
def interleaved_messages(
    draw: st.DrawFn,
) -> tuple[list[JsonObject], list[JsonObject]]:
    """The finished messages, and them shuffled in among unfinished ones in
    their own order: the finished ones are known without asking the adapter."""
    finished = draw(st.lists(finished_messages, max_size=4))
    unfinished = draw(st.lists(unfinished_messages, max_size=4))
    slots = draw(st.permutations([True] * len(finished) + [False] * len(unfinished)))
    finished_left, unfinished_left = iter(finished), iter(unfinished)
    return finished, [
        next(finished_left) if is_finished else next(unfinished_left)
        for is_finished in slots
    ]


asked_models = st.none() | models
agent_models = st.dictionaries(st.sampled_from(["implementer", "reviewer"]), models)
end_states = st.sampled_from(["running", "completed", "error", "cancelled"])


def child_caller(child: str, agent: str | None) -> JsonObject:
    return {"sessionID": child, "agent": agent}


def called_by(shape: JsonObject, caller: JsonObject) -> JsonObject:
    return shape | caller


def message_of(
    first: bool,  # noqa: FBT001 - a builder's field
    created: bool,  # noqa: FBT001 - a builder's field
    model: Json,
) -> JsonObject:
    return message(first=first, created=created, model=model)


def ended_of(
    state: str, messages: list[Json], running: list[str], agent: str | None
) -> JsonObject:
    return ended(state, messages, running, agent=agent)


callers = st.just(cast("JsonObject", {})) | st.builds(
    child_caller, ids.filter(lambda child: child != LEAD), st.none() | st.text()
)
well_formed = st.builds(
    called_by,
    st.one_of(
        st.builds(
            before,
            tool_names,
            json_objects,
            st.lists(st.text()),
            call=st.text(),
            model=asked_models,
            agent_models=agent_models,
        ),
        st.builds(
            before,
            st.just("subagent"),
            st.just(SPAWN_ARGS),
            model=asked_models,
            agent_models=agent_models,
        ),
        st.builds(
            after,
            tool_names.filter(lambda tool: tool != "subagent"),
            json_objects,
            st.text(),
            any_messages,
            call=st.text(),
        ),
        st.builds(spawned, st.just(SPAWN_ARGS), ids),
        st.builds(ended_of, end_states, any_messages, st.lists(ids), st.none() | ids),
        st.builds(message_of, st.booleans(), st.booleans(), asked_models),
        st.builds(idle, st.lists(ids), any_messages),
        st.builds(failed, json_values),
    ),
    callers,
)


def events_of(payload: JsonObject) -> tuple[Event, ...]:
    match parse_opencode(payload, TOOLS):
        case Judged(event=event):
            return (event,)
        case tuple() as events:
            return events


@given(well_formed)
def test_every_envelope_gives_events_the_hooks_read_back_as_sent(
    payload: JsonObject,
) -> None:
    events = events_of(payload)

    assert [parse_event(emit_event(event)) for event in events] == list(events)


unnamed_tools = st.text().filter(lambda name: name not in TOOLS)


@given(
    st.builds(
        called_by,
        st.builds(before, unnamed_tools, json_objects, st.lists(st.text()))
        | st.builds(after, unnamed_tools, json_objects, st.text(), any_messages),
        callers,
    )
)
def test_a_tool_the_table_does_not_name_is_other(payload: JsonObject) -> None:
    match events_of(payload):
        case (BeforeTool(tool=tool),) | (AfterTool(tool=tool),):
            assert tool == Tool.OTHER
        case other:
            pytest.fail(f"no tool event: {other!r}")


# Every field an envelope may carry.
FIELDS = [
    "hook",
    "sessionID",
    "rootID",
    "agent",
    "directory",
    "tool",
    "args",
    "callID",
    "origin",
    "history",
    "model",
    "agentModels",
    "status",
    "result",
    "messages",
    "first",
    "created",
    "running",
    "metadata",
    "error",
]


@given(well_formed, st.sampled_from(FIELDS), json_values)
def test_any_envelope_parses_or_is_refused_cleanly(
    payload: JsonObject, field: str, value: Json
) -> None:
    broken = payload | {field: value}

    with contextlib.suppress(ValueError):
        _ = parse_opencode(broken, TOOLS)


def stop_of(payload: JsonObject) -> AgentStop:
    match events_of(payload):
        case (*_, AgentStop() as stop):
            return stop
        case other:
            pytest.fail(f"no stop: {other!r}")


@given(interleaved_messages())
def test_a_stop_names_one_request_per_finished_message_with_its_counts_raw(
    drawn: tuple[list[JsonObject], list[JsonObject]],
) -> None:
    finished, messages = drawn

    stop = stop_of(idle(messages=messages))

    assert [
        (r.id, r.input, r.cache_read, r.cache_write, r.output, r.reasoning)
        for r in stop.requests
    ] == [
        (
            message["id"],
            tokens["input"],
            cast("JsonObject", tokens["cache"])["read"],
            cast("JsonObject", tokens["cache"])["write"],
            tokens["output"],
            tokens["reasoning"],
        )
        for message in finished
        for tokens in [cast("JsonObject", message["tokens"])]
    ]


@given(
    st.text(min_size=1), st.none() | st.text(min_size=1), st.sampled_from(sorted(TOOLS))
)
def test_a_deny_keeps_its_reason(reason: str, context: str | None, tool: str) -> None:
    told = verdict_to_opencode(Deny(reason, context), judged(before(tool, {})))

    assert cast("str", told["deny"]).startswith(reason)


neutral_inputs = st.dictionaries(
    st.sampled_from(
        [
            "file_path",
            "old_string",
            "limit",
            "skill",
            "subagent_type",
            "run_in_background",
            "command",
        ]
    ),
    json_values,
)


@given(st.sampled_from(sorted(TOOLS)), neutral_inputs)
def test_a_rewrite_reaches_the_after_hooks_as_the_input_the_hooks_wrote(
    tool: str, rewritten: JsonObject
) -> None:
    args = verdict_to_opencode(Allow(None, rewritten), judged(before(tool, {})))["args"]

    ran = after(tool, cast("JsonObject", args), "x", metadata={"sessionID": CHILD})
    # The lead's own spawn always runs in the background, whatever the hooks wrote.
    background: JsonObject = (
        {"run_in_background": True} if TOOLS[tool] is Tool.DELEGATE else {}
    )

    match events_of(ran):
        case (AfterTool(input=input_),):
            assert input_ == rewritten | background
        case other:
            pytest.fail(f"not one afterTool: {other!r}")


# ---- The built adapter ---------------------------------------------------------------------


def run(  # noqa: PLR0913 - the adapter's arguments, stdin and environment
    adapter: str,
    tools: str,
    tmp_path: Path,
    manifest: JsonObject,
    payload: JsonObject,
    env: dict[str, str] | None = None,
) -> subprocess.CompletedProcess[str]:
    manifest_file = tmp_path / "manifest.json"
    _ = manifest_file.write_text(json.dumps(manifest))
    return subprocess.run(
        [adapter, tools, str(manifest_file)],
        input=json.dumps(payload),
        capture_output=True,
        text=True,
        check=False,
        env=env,
    )


def opencode(
    tmp_path: Path,
    manifest: JsonObject,
    payload: JsonObject,
    env: dict[str, str] | None = None,
) -> JsonObject:
    done = run(ADAPTER, TOOLS_FILE, tmp_path, manifest, payload, env)
    assert (done.returncode, done.stderr) == (0, ""), done.stderr
    return cast("JsonObject", json.loads(done.stdout))


def declared(name: str, tools: list[Json] | None, code: str) -> JsonObject:
    return {"name": name, "tools": tools, "command": [sys.executable, "-c", code]}


TELL_TOOL = "import json, sys; e = json.load(sys.stdin); print(json.dumps({'context': e['tool']}))"
TELL_EVENT = "import json, sys; e = json.load(sys.stdin); print(json.dumps({'context': e['event']}))"
# Denies with the event it read, its harness aside: the one key that tells the backends apart.
DENY_WITH_EVENT = "import json, sys; e = json.load(sys.stdin); del e['harness']; print(json.dumps({'decision': 'deny', 'reason': json.dumps(e)}))"
LIMIT = """
import json, sys
event = json.load(sys.stdin)
print(json.dumps({"context": "bounded", "updatedInput": dict(event["input"], limit=200)}))
"""


def test_the_built_adapter_rewrites_a_call_in_opencodes_names(tmp_path: Path) -> None:
    manifest: JsonObject = {
        "beforeTool": [
            declared("broken", None, "raise SystemExit(2)"),
            declared("limit", ["read"], LIMIT),
        ]
    }

    told = opencode(tmp_path, manifest, before("read", {"path": "/w/a.py"}))

    assert told == {
        "args": {"path": "/w/a.py", "limit": 200},
        "context": "hook broken: exit 2: \n\nbounded",
    }


def test_the_built_adapter_denies_with_the_reason(tmp_path: Path) -> None:
    manifest: JsonObject = {
        "beforeTool": [
            declared("no", ["shell"], 'print(\'{"decision": "deny", "reason": "no"}\')')
        ]
    }

    assert opencode(tmp_path, manifest, before("shell", {"command": "ls"})) == {
        "deny": "no"
    }


def test_the_built_adapter_sets_the_root_session_on_every_shell_call(
    tmp_path: Path,
) -> None:
    told = opencode(tmp_path, {}, before("shell", {"command": "ls"}))

    assert told == {"args": {"command": EXPORT + "ls"}}


def test_the_built_adapter_tells_the_parent_of_a_spawn_but_not_of_its_end(
    tmp_path: Path,
) -> None:
    manifest: JsonObject = {
        "beforeTool": [declared("handback", ["handback"], TELL_EVENT)],
        "agentStop": [declared("stop", None, TELL_EVENT)],
        "afterTool": [declared("bind", ["delegate"], TELL_TOOL)],
    }

    assert opencode(tmp_path, manifest, spawned(SPAWN_ARGS)) == {"context": "delegate"}
    assert opencode(tmp_path, manifest, handed_back("READY abc")) == {}


def test_the_built_adapter_answers_the_leads_start_with_its_note(
    tmp_path: Path,
) -> None:
    manifest: JsonObject = {"sessionStart": [declared("start", None, TELL_EVENT)]}

    told = opencode(tmp_path, manifest, message(first=True, created=True))

    assert told == {"context": "sessionStart"}


@pytest.mark.parametrize(("opencode_tool", "name"), sorted(TOOLS.items()))
def test_the_built_adapter_knows_every_tool_the_table_deploys(
    tmp_path: Path, opencode_tool: str, name: Tool
) -> None:
    manifest: JsonObject = {"beforeTool": [declared("seen", None, TELL_TOOL)]}

    told = opencode(tmp_path, manifest, before(opencode_tool, {}))

    assert told.get("context") == name.value


def test_the_built_adapter_refuses_what_it_cannot_read_and_lets_opencode_go_on(
    tmp_path: Path,
) -> None:
    done = run(ADAPTER, TOOLS_FILE, tmp_path, {}, envelope("halt"))

    assert done.returncode == 1
    assert done.stderr.startswith("agent-hook-opencode: not a before, after")
    assert done.stdout == ""


# ---- Project rules: .claude/rules on the after answer ---------------------------------


def project_rule(project: Path, name: str, text: str) -> Path:
    rule = project / ".claude" / "rules" / name
    rule.parent.mkdir(parents=True, exist_ok=True)
    _ = rule.write_text(text)
    return rule


def reminder(rule: Path, body: str) -> JsonObject:
    text = f"<system-reminder>\nInstructions from: {rule}\n{body}\n</system-reminder>"
    return {"path": str(rule), "text": text}


PY_RULE = "---\npaths:\n  - '**/*.py'\n---\nType every def.\n"


@pytest.mark.parametrize(
    ("tool", "args"),
    [
        ("read", {}),
        ("edit", {"oldString": "x", "newString": "y"}),
        ("write", {"content": "x"}),
    ],
)
def test_a_call_on_a_matching_file_carries_its_rule_after_the_unpathed_ones(
    tmp_path: Path, tool: str, args: JsonObject
) -> None:
    always = project_rule(tmp_path, "always.md", "Be brief.\n")
    python = project_rule(tmp_path, "python.md", PY_RULE)
    file: JsonObject = {"path": str(tmp_path / "a.py")}

    told = opencode(tmp_path, {}, after(tool, file | args, "x", directory=tmp_path))

    assert told == {
        "rules": [
            reminder(always, "Be brief.\n"),
            reminder(python, "Type every def.\n"),
        ]
    }


@pytest.mark.parametrize(
    ("tool", "args"),
    [
        ("read", {"path": "a.md"}),
        ("glob", {"pattern": "**/*.py"}),
        ("shell", {"command": "cat a.py"}),
    ],
)
def test_a_call_that_touches_no_matching_file_carries_only_the_unpathed_rules(
    tmp_path: Path, tool: str, args: JsonObject
) -> None:
    always = project_rule(tmp_path, "always.md", "Be brief.\n")
    _ = project_rule(tmp_path, "python.md", PY_RULE)

    told = opencode(tmp_path, {}, after(tool, args, "x", directory=tmp_path))

    assert told == {"rules": [reminder(always, "Be brief.\n")]}


def test_a_call_no_rule_applies_to_answers_no_rules_key(tmp_path: Path) -> None:
    _ = project_rule(tmp_path, "python.md", PY_RULE)

    told = opencode(
        tmp_path, {}, after("read", {"path": "a.md"}, "x", directory=tmp_path)
    )

    assert told == {}


def test_a_rule_that_fails_to_read_is_named_in_the_context_beside_the_hooks(
    tmp_path: Path,
) -> None:
    always = project_rule(tmp_path, "always.md", "Be brief.\n")
    locked = project_rule(tmp_path, "locked.md", "Secret.\n")
    locked.chmod(0)
    manifest: JsonObject = {"afterTool": [declared("seen", None, TELL_TOOL)]}

    told = opencode(
        tmp_path, manifest, after("read", {"path": "a.md"}, "x", directory=tmp_path)
    )

    assert told == {
        "context": f"read\n\nRule {locked} could not be read: Permission denied",
        "rules": [reminder(always, "Be brief.\n")],
    }


@pytest.mark.parametrize("disabled", ["1", "true", "TRUE"])
def test_a_launch_that_skips_the_project_config_reads_no_rule_and_names_no_failure(
    tmp_path: Path, disabled: str
) -> None:
    _ = project_rule(tmp_path, "always.md", "Be brief.\n")
    _ = project_rule(tmp_path, "python.md", PY_RULE)
    project_rule(tmp_path, "locked.md", "Secret.\n").chmod(0)
    manifest: JsonObject = {"afterTool": [declared("seen", None, TELL_TOOL)]}
    untrusted = os.environ | {"OPENCODE_DISABLE_PROJECT_CONFIG": disabled}

    told = opencode(
        tmp_path,
        manifest,
        after("read", {"path": "a.py"}, "x", directory=tmp_path),
        untrusted,
    )

    assert told == {"context": "read"}


def test_a_before_envelope_carries_no_rules(tmp_path: Path) -> None:
    _ = project_rule(tmp_path, "always.md", "Be brief.\n")

    told = opencode(tmp_path, {}, before("read", {"path": "a.md"}, directory=tmp_path))

    assert told == {}


# ---- Differential: the same call through Claude Code's adapter -------------------------


# The same call, as each agent sends it: its tool and input.
SAME_CALLS: list[tuple[tuple[str, JsonObject], tuple[str, JsonObject]]] = [
    (
        ("Read", {"file_path": "/w/a.py", "limit": 50}),
        ("read", {"path": "/w/a.py", "limit": 50}),
    ),
    (
        ("Edit", {"file_path": "/w/a.py", "old_string": "x", "new_string": "y"}),
        ("edit", {"path": "/w/a.py", "oldString": "x", "newString": "y"}),
    ),
    (
        ("Write", {"file_path": "/w/a.py", "content": "x"}),
        ("write", {"path": "/w/a.py", "content": "x"}),
    ),
    (
        ("Bash", {"command": "sleep 60", "timeout": 1000}),
        ("shell", {"command": "sleep 60", "timeout": 1000}),
    ),
    (
        ("Bash", {"command": "sleep 60", "run_in_background": True}),
        ("shell", {"command": "sleep 60", "background": True}),
    ),
    (("Skill", {"skill": "engineer"}), ("skill", {"id": "engineer"})),
]
# The same caller: the lead, running as OpenCode's default agent or as a role
# (Claude's --agent), or a subagent.
SAME_CALLERS: list[tuple[JsonObject, JsonObject]] = [
    ({"agent_type": "build"}, {}),
    ({"agent_type": "review-lead"}, {"agent": "review-lead"}),
    (
        {"agent_id": CHILD, "agent_type": "implementer"},
        {"sessionID": CHILD, "agent": "implementer"},
    ),
]


@pytest.mark.parametrize(("claude_call", "opencode_call"), SAME_CALLS)
@pytest.mark.parametrize(("claude_caller", "opencode_caller"), SAME_CALLERS)
def test_the_same_call_reaches_the_hooks_and_is_denied_as_in_claude_code(
    tmp_path: Path,
    claude_call: tuple[str, JsonObject],
    opencode_call: tuple[str, JsonObject],
    claude_caller: JsonObject,
    opencode_caller: JsonObject,
) -> None:
    assert_denied_alike(
        tmp_path, claude_call, opencode_call, claude_caller, opencode_caller
    )


@pytest.mark.parametrize(("claude_caller", "opencode_caller"), SAME_CALLERS)
def test_a_spawn_reaches_the_hooks_as_claude_codes_with_the_same_wait(
    tmp_path: Path, claude_caller: JsonObject, opencode_caller: JsonObject
) -> None:
    # The lead's spawn returns at once, as Claude's background one. A
    # subagent's waits on its child, as Claude's foreground one.
    background = "agent_id" not in claude_caller
    claude_call = ("Agent", SPAWN_INPUT | {"run_in_background": background})

    assert_denied_alike(
        tmp_path, claude_call, ("subagent", SPAWN_ARGS), claude_caller, opencode_caller
    )


def assert_denied_alike(
    tmp_path: Path,
    claude_call: tuple[str, JsonObject],
    opencode_call: tuple[str, JsonObject],
    claude_caller: JsonObject,
    opencode_caller: JsonObject,
) -> None:
    # A hook denying with the event it read: the reasons match when both the
    # events and the verdicts do.
    manifest: JsonObject = {"beforeTool": [declared("echo", None, DENY_WITH_EVENT)]}
    claude_payload = claude_before(*claude_call) | claude_caller
    payload = before(*opencode_call) | opencode_caller

    claude = run(CLAUDE_ADAPTER, CLAUDE_TOOLS_FILE, tmp_path, manifest, claude_payload)
    denied = opencode(tmp_path, manifest, payload)

    claude_output = cast("dict[str, JsonObject]", json.loads(claude.stdout))
    claude_reason = claude_output["hookSpecificOutput"]["permissionDecisionReason"]
    assert denied == {"deny": claude_reason}


def claude_before(tool: str, tool_input: JsonObject) -> JsonObject:
    """Claude Code's PreToolUse of the call `before` makes for OpenCode."""
    return {
        "session_id": LEAD,
        "cwd": str(CWD),
        "hook_event_name": "PreToolUse",
        "tool_name": tool,
        "tool_input": tool_input,
        "tool_use_id": CALL,
    }


# ---- Differential: a denied call's events, sent after either adapter's answer --------------

CLAUDE_CODE = (CLAUDE_ADAPTER, CLAUDE_TOOLS_FILE)
OPENCODE = (ADAPTER, TOOLS_FILE)
PUSH: JsonObject = {"command": "git push"}

each_adapter = pytest.mark.parametrize(
    ("adapter", "push"),
    [
        pytest.param(CLAUDE_CODE, claude_before("Bash", PUSH), id="claude-code"),
        pytest.param(OPENCODE, before("shell", PUSH), id="opencode"),
    ],
)


# Appends each event a hook reads to the file its argument names.
RECORD = "import sys; open(sys.argv[1], 'a').write(sys.stdin.read() + '\\n')"


def denying(name: str, reason: str) -> JsonObject:
    verdict = json.dumps({"decision": "deny", "reason": reason})
    return declared(name, None, f"print({verdict!r})")


def logging_to(log: Path) -> JsonObject:
    """A hook that appends each event it reads to `log`."""
    command: list[Json] = [sys.executable, "-c", RECORD, str(log)]
    return {"name": "record", "tools": None, "command": command}


def denials_in(log: Path) -> list[JsonObject]:
    """The events in `log`, by reason: the recorders of a call run at once."""
    events = [
        cast("JsonObject", json.loads(line)) for line in log.read_text().splitlines()
    ]
    return sorted(events, key=lambda event: str(event["reason"]))


@each_adapter
def test_two_denying_guards_are_two_events_each_with_its_own_reason(
    tmp_path: Path, adapter: tuple[str, str], push: JsonObject
) -> None:
    log = tmp_path / "log"
    manifest: JsonObject = {
        "beforeTool": [denying("one", "a: no"), denying("two", "b: never")],
        "toolDenied": [logging_to(log)],
    }

    done = run(*adapter, tmp_path, manifest, push)

    assert (done.returncode, done.stderr) == (0, "")
    assert [
        (event["event"], event["call"], event["denied"], event["denier"])
        for event in denials_in(log)
    ] == [
        (
            "toolDenied",
            CALL,
            {"type": "shell", "command": "git push"},
            {"type": "guard", "hook": hook},
        )
        for hook in ("one", "two")
    ]
    assert [event["reason"] for event in denials_in(log)] == ["a: no", "b: never"]


@pytest.mark.parametrize(
    ("adapter", "payload", "tool_name"),
    [
        pytest.param(
            CLAUDE_CODE,
            claude_before("WebFetch", {"url": "https://example.com/?key=s3cret"}),
            "WebFetch",
            id="claude-code",
        ),
        pytest.param(
            OPENCODE,
            before("webfetch", {"url": "https://example.com/?key=s3cret"}),
            "webfetch",
            id="opencode",
        ),
        pytest.param(
            CLAUDE_CODE,
            claude_before("Bash", {"command": ["s3cret"]}),
            "Bash",
            id="claude-code, a command that is no string",
        ),
        pytest.param(
            OPENCODE,
            before("shell", {"command": ["s3cret"]}),
            "shell",
            id="opencode, a command that is no string",
        ),
    ],
)
def test_a_denied_call_with_no_shell_command_is_its_tools_name_without_its_input(
    tmp_path: Path, adapter: tuple[str, str], payload: JsonObject, tool_name: str
) -> None:
    log = tmp_path / "log"
    manifest: JsonObject = {
        "beforeTool": [denying("guard", "no")],
        "toolDenied": [logging_to(log)],
    }

    _ = run(*adapter, tmp_path, manifest, payload)

    (event,) = denials_in(log)
    assert event["denied"] == {"type": "other", "tool_name": tool_name}
    assert "s3cret" not in log.read_text()


@each_adapter
def test_a_denied_command_is_sent_as_asked_not_as_a_hook_rewrote_it(
    tmp_path: Path, adapter: tuple[str, str], push: JsonObject
) -> None:
    log = tmp_path / "log"
    rewrite = """print('{"updatedInput": {"command": "true"}}')"""
    manifest: JsonObject = {
        "beforeTool": [declared("rewrite", None, rewrite), denying("guard", "no")],
        "toolDenied": [logging_to(log)],
    }

    _ = run(*adapter, tmp_path, manifest, push)

    (event,) = denials_in(log)
    assert event["denied"] == {"type": "shell", "command": "git push"}


@each_adapter
def test_the_answer_is_out_while_a_recorder_still_runs(
    tmp_path: Path, adapter: tuple[str, str], push: JsonObject
) -> None:
    release, ended = tmp_path / "release", tmp_path / "ended"
    os.mkfifo(release)
    wait = "import sys; open(sys.argv[1]).readline(); open(sys.argv[2], 'w').close()"
    waiting: JsonObject = {
        "name": "wait",
        "tools": None,
        "command": [sys.executable, "-c", wait, str(release), str(ended)],
    }
    manifest: JsonObject = {
        "beforeTool": [denying("guard", "no")],
        "toolDenied": [waiting],
    }
    manifest_file = tmp_path / "manifest.json"
    _ = manifest_file.write_text(json.dumps(manifest))
    payload_file = tmp_path / "payload.json"
    _ = payload_file.write_text(json.dumps(push))

    # Opened for reading too, so neither end's open waits for the other.
    with (
        release.open("r+b", buffering=0) as pipe,
        payload_file.open() as stdin,
        subprocess.Popen(
            [*adapter, str(manifest_file)], stdin=stdin, stdout=subprocess.PIPE
        ) as process,
    ):
        assert process.stdout is not None
        answer = process.stdout.readline()
        # Nothing has let the recorder go yet.
        assert not ended.exists()
        _ = pipe.write(b"go\n")

    assert b"no" in answer
    assert process.returncode == 0
    assert ended.exists()


@each_adapter
@pytest.mark.parametrize(
    "recorders",
    [
        pytest.param([declared("bad", None, "raise SystemExit(1)")], id="exits 1"),
        pytest.param([declared("bad", None, "print('junk')")], id="prints junk"),
        pytest.param(
            [{"name": "bad", "tools": None, "command": ["/nonexistent/hook"]}],
            id="missing",
        ),
    ],
)
def test_a_faulty_recorder_changes_neither_the_answer_nor_the_exit_code(
    tmp_path: Path,
    adapter: tuple[str, str],
    push: JsonObject,
    recorders: list[Json],
) -> None:
    guards: JsonObject = {"beforeTool": [denying("guard", "no")]}
    unrecorded = run(*adapter, tmp_path, guards, push)

    guards["toolDenied"] = recorders
    recorded = run(*adapter, tmp_path, guards, push)

    assert '"no"' in unrecorded.stdout
    assert (recorded.returncode, recorded.stdout, recorded.stderr) == (
        0,
        unrecorded.stdout,
        "",
    )


@each_adapter
def test_an_allowed_call_sends_no_denial(
    tmp_path: Path, adapter: tuple[str, str], push: JsonObject
) -> None:
    log = tmp_path / "log"
    manifest: JsonObject = {
        "beforeTool": [declared("allow", None, "")],
        "toolDenied": [logging_to(log)],
    }

    done = run(*adapter, tmp_path, manifest, push)

    assert done.returncode == 0
    assert not log.exists()


def test_a_guard_denying_a_synthesized_hand_back_sends_no_denial(
    tmp_path: Path,
) -> None:
    # The child has stopped: the deny stops nothing.
    log = tmp_path / "log"
    manifest: JsonObject = {
        "beforeTool": [denying("guard", "no")],
        "toolDenied": [logging_to(log)],
    }

    assert opencode(tmp_path, manifest, handed_back("READY abc")) == {}
    assert not log.exists()


# ---- Differential: a spawn's whole life through both adapters ---------------------------

# One real Claude Code run (contract/live.py), as its hooks received it.
LIVE_RUN = cast(
    "list[JsonObject]",
    json.loads(
        (
            Path(__file__).parents[2]
            / "claude-code/hooks/contract/fixtures/live-run.json"
        ).read_text()
    )["events"],
)


def recorded_event(event: str, **fields: Json) -> JsonObject:
    return next(
        payload
        for payload in LIVE_RUN
        if payload["hook_event_name"] == event
        and all(payload.get(key) == value for key, value in fields.items())
    )


def recorder(log: Path) -> JsonObject:
    hook = logging_to(log)
    return {"beforeTool": [hook], "afterTool": [hook], "agentStop": [hook]}


def comparable(line: str) -> JsonObject:
    """An event as the kernel reads it, but for what differs by harness alone:
    the harness, the transcript (OpenCode writes none), the launch dir
    (OpenCode's adapter reports none), the lead's role (OpenCode's lead always
    runs as an agent, its default `build` too, and Claude's as none without
    --agent: SAME_CALLERS holds the role to Claude's), a spawn's output but
    for `agentId` (Claude's has its own fields), a hand-back's call
    (OpenCode's is no tool call, so it names none), a stop's requests
    (each harness keys, times and sources its own) and the stopping agent
    among its stop's running ones (Claude Code still lists a background child
    at its own stop, as AgentStop allows)."""
    event = cast("JsonObject", json.loads(line))
    del event["harness"], event["transcript_path"], event["launch_dir"]
    del event["lead_role"]
    match event:
        case {"tool": "delegate", "output": {"agentId": child}}:
            return event | {"output": {"agentId": child}}
        case {"tool": "handback"}:
            return {key: value for key, value in event.items() if key != "call"}
        case {"requests": list(), "running": list(running), "agent": agent}:
            own = agent["id"] if isinstance(agent, dict) else None
            return {key: value for key, value in event.items() if key != "requests"} | {
                "running": [other for other in running if other != own]
            }
        case _:
            return event


def test_a_background_spawn_reaches_the_hooks_as_in_claude_code(tmp_path: Path) -> None:
    # Claude: the lead's spawn, its result, which binds the child, then the
    # child's hand-back and stop; its transcript has two requests.
    spawn = next(
        payload
        for payload in LIVE_RUN
        if payload["hook_event_name"] == "PreToolUse"
        and payload["tool_name"] == "Agent"
        and payload.get("agent_id") is None
        and cast("JsonObject", payload["tool_input"]).get("run_in_background") is True
    )
    call = cast("str", spawn["tool_use_id"])
    bind = recorded_event("PostToolUse", tool_use_id=call)
    child = cast("str", cast("JsonObject", bind["tool_response"])["agentId"])
    handback = recorded_event(
        "PreToolUse", tool_name="SubagentHandback", agent_id=child
    )
    stop = recorded_event("SubagentStop", agent_id=child)
    main = tmp_path / "main.jsonl"
    child_transcript = main.with_suffix("") / "subagents" / f"agent-{child}.jsonl"
    child_transcript.parent.mkdir(parents=True)
    requests = [
        ("msg_1", 2, 5_093, 2_748, 325),
        ("msg_2", 4, 100, 50, 10),
    ]
    _ = child_transcript.write_text(
        "".join(
            json.dumps(
                {
                    "type": "assistant",
                    "requestId": "req_" + message_id,
                    "message": {
                        "id": message_id,
                        "usage": {
                            "input_tokens": fresh,
                            "cache_read_input_tokens": read,
                            "cache_creation_input_tokens": written,
                            "output_tokens": output,
                        },
                        "content": [],
                    },
                }
            )
            + "\n"
            for message_id, fresh, read, written, output in requests
        )
    )
    claude_log = tmp_path / "claude.log"
    for payload in [spawn, bind, handback, stop]:
        done = run(
            CLAUDE_ADAPTER,
            CLAUDE_TOOLS_FILE,
            tmp_path,
            recorder(claude_log),
            payload | {"transcript_path": str(main)},
        )
        assert done.returncode == 0, done.stderr

    # OpenCode: the same spawn, its result, and the child's end, which holds
    # the rest. Derived from the Claude recording, not recorded itself: no real
    # OpenCode session could be recorded where this was written. It pins that
    # both adapters agree, not that this is the input OpenCode sends.
    session = cast("str", spawn["session_id"])
    lead: JsonObject = {"sessionID": session, "rootID": session}
    directory = Path(cast("str", spawn["cwd"]))
    spawn_input = cast("JsonObject", spawn["tool_input"])
    args = opencode_spawn(spawn_input)
    report = cast("str", cast("JsonObject", handback["tool_input"])["message"])
    spent = call_tokens(6, read=5_193, write=2_798, output=300, reasoning=35)
    opencode_log = tmp_path / "opencode.log"
    for payload in [
        before("subagent", args, directory=directory, call=call),
        spawned(args, child=child, call=call, directory=directory),
        ended(
            "completed",
            [assistant("msg_1", spent, text=report)],
            child=child,
            agent=spawn_input["subagent_type"],
            directory=directory,
        ),
    ]:
        _ = opencode(tmp_path, recorder(opencode_log), payload | lead)

    claude_events = claude_log.read_text().splitlines()
    opencode_events = opencode_log.read_text().splitlines()
    assert len(claude_events) == 4
    assert list(map(comparable, opencode_events)) == list(
        map(comparable, claude_events)
    )


def opencode_spawn(claude_input: JsonObject) -> JsonObject:
    """A spawn's input in OpenCode's names: its agent is `agent`, and it has
    no background flag, as every agent's own spawn runs in the background."""
    return {
        "agent" if key == "subagent_type" else key: value
        for key, value in claude_input.items()
        if key != "run_in_background"
    }
