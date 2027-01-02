"""agy_protocol.py against payloads built as agy 1.6.5 sends them."""

import json
from pathlib import Path
from typing import cast

import pytest
from agent_hook import (
    AfterTool,
    Agent,
    AgentId,
    AgentStart,
    Allow,
    BeforeTool,
    ContextSize,
    Deny,
    ErrorKind,
    Event,
    Json,
    JsonObject,
    ModelId,
    PromptExpansion,
    Role,
    Root,
    SessionStart,
    Source,
    Spawned,
    Tool,
    Verdict,
    emit_event,
    parse_event,
)
from agy_payloads import (
    CHILD_ID,
    LEAD_ID,
    SIBLING_ID,
    TOOL_TABLE,
    injected,
    invocation,
    post_tool,
    pre_tool,
    prompt_submit,
    session_start,
    spawn_result,
    stop,
)
from agy_protocol import (
    LEAD,
    Called,
    Calling,
    Continue,
    ConversationId,
    Ended,
    Failed,
    HandBack,
    Invoking,
    KillAll,
    KillNamed,
    Prompted,
    SessionStarted,
    StillRunning,
    Stopped,
    after_tool,
    agent_error,
    agent_stop,
    before_tool,
    encoded,
    expansion,
    flush,
    handback,
    kill_target,
    parse_payload,
    parse_tools,
    rerun,
    resumed,
    retry,
    split_model,
    started,
    stop_answer,
    stop_decision,
    verdict_answer,
)
from hypothesis import example, given
from hypothesis import strategies as st
from json_strategies import json_objects, json_values

TOOLS = parse_tools(json.dumps(TOOL_TABLE))
SKILLS_DIR = Path("/nix/store/abc-config/kit/skills")
REVIEWER = Role("reviewer")
STEP = 48_000
ANSWER = 1_000_000
READ_LINES = 700
SIZE = ContextSize(10, None)
ANSWERED_BY = ModelId("gemini-4-neon")
VICTIMS = (ConversationId(CHILD_ID), ConversationId(SIBLING_ID))


def events(payload: JsonObject, role: Role = REVIEWER) -> tuple[Event, ...]:
    """Every event the translator can build from a payload."""
    match parse_payload(json.dumps(payload)):
        case SessionStarted() as start:
            return (started(role, start, "do it"),)
        case Invoking() as invoking:
            again = rerun(role, invoking, None)
            return (
                resumed(role, invoking),
                *(() if again is None else (again,)),
            )
        case Prompted() as prompted:
            expanded = expansion(role, prompted, {"qa"})
            return () if expanded is None else (expanded,)
        case Calling() as calling:
            return (before_tool(role, calling, TOOLS, SKILLS_DIR, READ_LINES),)
        case Called() as called:
            return after_tool(
                role, called, TOOLS, SKILLS_DIR, READ_LINES, SIZE, VICTIMS
            )
        case Stopped() as stopped:
            return (
                handback(role, stopped, "done", ANSWERED_BY),
                agent_stop(role, stopped, VICTIMS, "done", ANSWERED_BY, ()),
                agent_error(role, stopped, "Status: INTERNAL"),
            )


def before(name: str, args: JsonObject, own: str = LEAD_ID) -> BeforeTool:
    match events(pre_tool(name, args, own), LEAD):
        case (BeforeTool() as event,):
            return event
        case other:
            pytest.fail(f"no beforeTool: {other!r}")


def after(
    name: str, args: JsonObject, result: str = "", error: str = ""
) -> list[Event]:
    return list(events(post_tool(name, args, result, error), LEAD))


def stopped(payload: JsonObject) -> Stopped:
    match parse_payload(json.dumps(payload)):
        case Stopped() as parsed:
            return parsed
        case other:
            pytest.fail(f"no stop: {other!r}")


def joined(extra: JsonObject, known: JsonObject) -> JsonObject:
    return extra | known


owners = st.sampled_from([LEAD_ID, CHILD_ID])
names = st.sampled_from(sorted(TOOLS)) | st.text()
arguments = st.builds(
    joined,
    json_objects,
    st.dictionaries(
        st.sampled_from(["Path", "CommandLine", "Action", "StartLine", "EndLine"]),
        json_values | st.sampled_from(["kill", "kill_all", "list"]),
    ),
)
stops = st.builds(
    stop,
    owners,
    st.sampled_from(["NO_TOOL_CALL", "ERROR", "TERMINAL_CUSTOM_HOOK", "MAX_X"]),
    st.text(),
    idle=st.booleans(),
    continuing=st.booleans(),
)
well_formed = st.one_of(
    st.builds(session_start, owners),
    st.builds(invocation, owners, st.integers(0, 2), st.integers(0, 2)),
    st.builds(pre_tool, names, arguments, owners, st.text()),
    st.builds(post_tool, names, arguments, st.just(spawn_result()), st.text(), owners),
    stops,
    st.builds(prompt_submit, st.text() | st.just("/qa now")),
)
paths = st.lists(st.sampled_from(["", ".", "..", "a", "b c"]), max_size=5).map(
    lambda parts: "/" + "/".join(parts)
)


@given(well_formed, paths, paths)
def test_every_event_is_read_back_by_the_hooks_as_sent(
    payload: JsonObject, cwd: str, transcript: str
) -> None:
    built = events(payload | {"cwd": cwd, "transcriptPath": transcript})

    assert [parse_event(emit_event(event)) for event in built] == list(built)


# What the translator reads of a payload. agy sends more.
READ_FIELDS = {
    "hookEventName",
    "hook_event_name",
    "conversationId",
    "rootConversationId",
    "session_id",
    "cwd",
    "transcriptPath",
    "modelName",
    "invocationNum",
    "initialNumSteps",
    "toolCall",
    "result",
    "error",
    "terminationReason",
    "fullyIdle",
    "continuationActive",
    "prompt",
}


def with_a_wrong_type(payload: JsonObject) -> st.SearchStrategy[JsonObject]:
    """The payload with one field of its event in another JSON type."""

    def other(field: str) -> st.SearchStrategy[JsonObject]:
        # `type`, as Python takes a bool for an int.
        return json_values.filter(
            lambda value: type(value) is not type(payload[field])
        ).map(lambda value: payload | {field: value})

    return st.sampled_from(sorted(READ_FIELDS & payload.keys())).flatmap(other)


@given(well_formed.flatmap(with_a_wrong_type))
@example(invocation() | {"invocationNum": True})
@example(invocation() | {"initialNumSteps": False})
def test_a_field_of_another_type_is_refused(payload: JsonObject) -> None:
    with pytest.raises(ValueError, match=r"."):
        _ = parse_payload(json.dumps(payload))


@given(st.text())
@example("[" * 200_000)
@example("{}")
def test_text_that_is_no_payload_is_a_value_error(text: str) -> None:
    with pytest.raises(ValueError, match=r"."):
        _ = parse_payload(text)


def test_the_one_unsupported_event_is_named() -> None:
    with pytest.raises(ValueError, match="unsupported event PostInvocation"):
        _ = parse_payload(json.dumps(invocation(event="PostInvocation")))


@pytest.mark.parametrize("bad", ["../x", LEAD_ID.upper(), LEAD_ID.replace("-", "")])
def test_an_id_that_is_no_canonical_uuid_is_refused(bad: str) -> None:
    with pytest.raises(ValueError, match="UUID"):
        _ = parse_payload(json.dumps(session_start(bad)))


def test_the_lead_and_a_child_start_as_their_own_event() -> None:
    (lead,), (child,) = events(session_start(), LEAD), events(session_start(CHILD_ID))

    match lead, child:
        case SessionStart(caller=Root(None), source=Source.STARTUP), AgentStart():
            assert child.session == LEAD_ID
            assert child.agent == Agent(AgentId(CHILD_ID), REVIEWER, "do it")
        case other:
            pytest.fail(f"not a session and an agent: {other!r}")


def test_a_session_another_role_leads_names_that_role() -> None:
    match events(session_start(), REVIEWER):
        case (SessionStart(caller=leader),):
            assert leader == Root(REVIEWER)
        case other:
            pytest.fail(f"no sessionStart: {other!r}")


@pytest.mark.parametrize(
    ("running", "model"),
    [("gemini-4-neon-high", "gemini-4-neon"), ("auto", None), ("", None)],
)
def test_a_start_names_the_model_without_its_effort(
    running: str, model: str | None
) -> None:
    for payload in (session_start(), invocation()):
        match events(payload | {"modelName": running}):
            case (SessionStart(model=known),):
                assert (None if known is None else known.name) == model
            case other:
                pytest.fail(f"no sessionStart: {other!r}")


@pytest.mark.parametrize(
    ("own", "number", "steps", "again"),
    [
        (CHILD_ID, 0, 1, True),
        (CHILD_ID, 0, 4, True),
        (CHILD_ID, 0, 0, False),
        (CHILD_ID, 1, 4, False),
        (LEAD_ID, 0, 4, False),
    ],
)
def test_only_a_new_run_of_a_child_starts_it_again(
    own: str, number: int, steps: int, *, again: bool
) -> None:
    built = events(invocation(own, number, steps))

    assert any(isinstance(event, AgentStart) for event in built) == again


@pytest.mark.parametrize(
    ("name", "args", "tool", "neutral"),
    [
        (
            "run_command",
            {"CommandLine": "ls", "command": "forged"},
            Tool.SHELL,
            {"command": "ls", "run_in_background": True},
        ),
        (
            "read_file",
            {"Path": "/a", "limit": 1},
            Tool.READ,
            {"file_path": "/a"},
        ),
        (
            "read_file",
            {"Path": "/a", "offset": 9},
            Tool.READ,
            {"file_path": "/a"},
        ),
        ("write_file", {"Path": "/a"}, Tool.WRITE, {"file_path": "/a"}),
        ("edit_file", {"Path": "/a"}, Tool.EDIT, {"file_path": "/a"}),
        (
            "send_message",
            {"Recipient": CHILD_ID, "Message": "hi"},
            Tool.CONTINUE_AGENT,
            {"to": CHILD_ID, "message": "hi"},
        ),
        ("manage_subagents", {"Action": "list"}, Tool.OTHER, {"Action": "list"}),
        (
            "manage_subagents",
            {"Action": "kill_all"},
            Tool.STOP_AGENT,
            {"Action": "kill_all"},
        ),
        ("manage_task", {"Action": "kill"}, Tool.OTHER, {"Action": "kill"}),
        (
            "read_file",
            {"Path": f"{SKILLS_DIR}/qa/SKILL.md"},
            Tool.SKILL,
            {"skill": "qa"},
        ),
        (
            "read_file",
            {"Path": f"{SKILLS_DIR}/qa/notes.md"},
            Tool.READ,
            {"file_path": f"{SKILLS_DIR}/qa/notes.md"},
        ),
        (
            "read_file",
            {"Path": f"{SKILLS_DIR}/../SKILL.md"},
            Tool.READ,
            {"file_path": f"{SKILLS_DIR}/../SKILL.md"},
        ),
        (
            "write_file",
            {"Path": f"{SKILLS_DIR}/qa/SKILL.md"},
            Tool.WRITE,
            {"file_path": f"{SKILLS_DIR}/qa/SKILL.md"},
        ),
    ],
)
def test_a_call_reaches_the_guards_in_their_words(
    name: str, args: JsonObject, tool: Tool, neutral: JsonObject
) -> None:
    event = before(name, args)

    assert (event.tool, event.input) == (tool, neutral)


@pytest.mark.parametrize(
    ("args", "limit"),
    [
        ({"StartLine": 5, "EndLine": 9, "limit": 1}, 5),
        ({"EndLine": 9}, 9),
        ({"StartLine": 5}, READ_LINES),
        ({"ByteOffset": 5}, READ_LINES),
    ],
)
def test_a_ranged_read_has_a_limit(args: JsonObject, limit: int) -> None:
    assert before("read_file", {"Path": "/a"} | args).input["limit"] == limit


@pytest.mark.parametrize(("own", "background"), [(LEAD_ID, True), (CHILD_ID, False)])
def test_only_the_leads_spawn_runs_in_the_background(
    own: str, *, background: bool
) -> None:
    event = before("invoke_subagent", {"TypeName": "qa", "Prompt": "go"}, own)

    assert event.input == {
        "subagent_type": "qa",
        "prompt": "go",
        "run_in_background": background,
        "model": "gemini-4-neon",
    }
    assert isinstance(event.caller, Root if background else Spawned)


@pytest.mark.parametrize(
    ("running", "args", "model"),
    [
        ("gemini-4-neon-high", {}, "gemini-4-neon"),
        ("gemini-4-neon-high", {"Model": "inherit"}, "gemini-4-neon"),
        ("gemini-4-neon-high", {"Model": "flash"}, None),
        ("gemini-4-neon-high", {"Model": "flash", "model": "forged"}, None),
        ("auto", {"model": "forged"}, None),
    ],
)
def test_a_spawn_names_the_model_it_is_known_to_run_on(
    running: str, args: JsonObject, model: str | None
) -> None:
    payload = pre_tool("invoke_subagent", args) | {"modelName": running}

    match events(payload):
        case (BeforeTool(input=spawn, provider=provider),):
            assert spawn.get("model") == model
            assert provider == (None if model is None else "gcp.gen_ai")
        case other:
            pytest.fail(f"no beforeTool: {other!r}")


@pytest.mark.parametrize(
    ("name", "split"),
    [
        ("gemini-4-neon-high", ("gemini-4-neon", "high")),
        ("gemini-4-neon-xhigh", ("gemini-4-neon", "xhigh")),
        ("gemini-3.1-flash-lite", ("gemini-3.1-flash-lite", None)),
        ("high", ("high", None)),
        ("auto", None),
        ("", None),
    ],
)
def test_a_model_name_is_split_from_its_effort(
    name: str, split: tuple[str, str | None] | None
) -> None:
    assert split_model(name) == split


@given(
    st.text() | st.builds("{}-{}".format, st.text(), st.sampled_from(["low", "max"]))
)
def test_a_split_model_name_joins_back(name: str) -> None:
    match split_model(name):
        case None:
            assert name in {"auto", ""}
        case model, None:
            assert model == name
        case model, effort:
            assert f"{model}-{effort}" == name


@pytest.mark.parametrize(
    ("name", "result", "error", "output"),
    [
        ("run_command", "OK\r\nrun 1\r\n", "", {"stdout": "OK\nrun 1\n"}),
        ("invoke_subagent", spawn_result(), "", {"agentId": CHILD_ID}),
        ("read_file", "1: hi", "", "1: hi"),
        ("run_command", "run 1", "context canceled", None),
        ("invoke_subagent", "", "not allowed", None),
    ],
)
def test_a_result_is_what_the_kernel_reads(
    name: str, result: str, error: str, output: Json
) -> None:
    match after(name, {}, result, error):
        case [AfterTool() as ran]:
            assert (ran.output, ran.context) == (output, SIZE)
        case other:
            pytest.fail(f"not one afterTool: {other!r}")


def told(built: list[Event]) -> list[tuple[Tool, Json, Json, ContextSize | None]]:
    return [
        (event.tool, event.input.get("task_id"), event.output, event.context)
        for event in built
        if isinstance(event, AfterTool)
    ]


def test_a_kill_stops_each_victim_and_a_failed_one_none() -> None:
    kill: JsonObject = {"Action": "kill", "ConversationIds": [CHILD_ID]}

    assert told(after("manage_subagents", kill, "killed")) == [
        (Tool.STOP_AGENT, CHILD_ID, "killed", SIZE),
        (Tool.STOP_AGENT, SIBLING_ID, "killed", None),
    ]
    assert told(after("manage_subagents", kill, error="no such")) == [
        (Tool.OTHER, None, None, SIZE)
    ]


def test_a_kill_with_no_victim_still_tells_the_context() -> None:
    payload = parse_payload(
        json.dumps(post_tool("manage_subagents", {"Action": "kill_all"}, "none"))
    )
    assert isinstance(payload, Called)

    built = after_tool(LEAD, payload, TOOLS, SKILLS_DIR, READ_LINES, SIZE, ())

    assert told(list(built)) == [(Tool.OTHER, None, "none", SIZE)]


@pytest.mark.parametrize(
    ("args", "error", "target"),
    [
        (
            {"Action": "kill", "ConversationIds": [CHILD_ID]},
            "",
            KillNamed((ConversationId(CHILD_ID),)),
        ),
        ({"Action": "kill_all"}, "", KillAll()),
        ({"Action": "kill_all"}, "failed", None),
        ({"Action": "list"}, "", None),
    ],
)
def test_a_kill_that_worked_names_its_target(
    args: JsonObject, error: str, target: KillNamed | KillAll | None
) -> None:
    payload = parse_payload(json.dumps(post_tool("manage_subagents", args, "", error)))

    assert isinstance(payload, Called)
    assert kill_target(payload, TOOLS) == target


@pytest.mark.parametrize(
    ("prompt", "expected"),
    [
        ("/qa the  app\nnow", ("qa", "the  app\nnow")),
        ("/qa", ("qa", "")),
        ("/unknown x", None),
        ("run /qa", None),
    ],
)
def test_a_typed_skill_expands(prompt: str, expected: tuple[str, str] | None) -> None:
    match events(prompt_submit(prompt)):
        case (PromptExpansion(skill=skill, args=args),):
            assert (skill, args) == expected
        case none:
            assert (none, expected) == ((), None)


@pytest.mark.parametrize(
    ("payload", "text", "decision"),
    [
        (stop(idle=False), "x", StillRunning()),
        (stop(CHILD_ID, "ERROR", "boom", idle=False), "x", StillRunning()),
        (stop(), "x", Ended("x")),
        (stop(continuing=True), "", Ended(None)),
        (stop(CHILD_ID), "x", HandBack("x")),
        (stop(CHILD_ID, "ERROR", "boom"), "old", Failed("boom")),
        (stop(CHILD_ID, continuing=True), " \n", HandBack(" \n")),
        (stop(CHILD_ID, "TERMINAL_CUSTOM_HOOK"), "", Ended(None)),
        (stop(CHILD_ID, "USER_CANCELED"), "READY, an older run's", Ended(None)),
        (stop(reason="USER_CANCELED"), "x", Ended(None)),
    ],
)
def test_a_stop_is_decided(payload: JsonObject, text: str, decision: object) -> None:
    assert stop_decision(stopped(payload), text) == decision


@pytest.mark.parametrize("own", [LEAD_ID, CHILD_ID])
def test_a_blank_last_text_continues(own: str) -> None:
    decision = stop_decision(stopped(stop(own)), " \n")

    assert stop_answer(decision, STEP)["decision"] == "continue"


def test_a_refused_hand_back_goes_on_with_the_reason() -> None:
    assert retry(Deny("no", "c"), continuing=False) == Continue("no\n\nc")


def test_a_continue_tells_its_reason_within_a_step() -> None:
    assert stop_answer(Continue("reason"), 4) == {
        "decision": "continue",
        "reason": "reas",
    }


def test_a_report_and_its_end_are_told_of_the_child_that_made_them() -> None:
    end = stopped(stop(CHILD_ID))
    child = Spawned(Agent(AgentId(CHILD_ID), REVIEWER, None))

    report = handback(REVIEWER, end, "READY", ANSWERED_BY)
    ended = agent_stop(REVIEWER, end, VICTIMS, "READY", ANSWERED_BY, ())

    assert (report.caller, report.input) == (child, {"message": "READY"})
    assert (ended.caller, ended.final_message) == (child, "READY")
    assert (report.response_model, ended.response_model) == (ANSWERED_BY, ANSWERED_BY)
    assert report.transcript == ended.transcript == end.conversation.transcript


def goes_on(payload: JsonObject, text: str, verdict: Verdict) -> bool:
    """Whether agy is told to continue at this Stop, its hand-back judged so."""
    end = stopped(payload)
    match stop_decision(end, text):
        case Continue():
            return True
        case HandBack():
            return retry(verdict, continuing=end.continuing) is not None
        case StillRunning() | Ended() | Failed():
            return False


texts = st.sampled_from(["", " \n", "done"])


@given(stops, texts, st.text())
def test_a_run_continues_at_most_once(
    payload: JsonObject, text: str, reason: str
) -> None:
    second = payload | {"continuationActive": True}

    assert not goes_on(second, text, Deny(reason))


@given(stops, st.text())
def test_a_refusal_sends_on_only_a_child_that_ended_by_itself(
    payload: JsonObject, reason: str
) -> None:
    refused = goes_on(payload, "done", Deny(reason))

    assert refused == (
        payload["conversationId"] == CHILD_ID
        and payload["terminationReason"] == "NO_TOOL_CALL"
        and payload["fullyIdle"] is True
        and payload["continuationActive"] is False
    )
    assert not goes_on(payload, "done", Allow())


@pytest.mark.parametrize(
    ("detail", "kind"),
    [
        ("Error 400, Status: INVALID_ARGUMENT, Details: []", ErrorKind.INVALID_REQUEST),
        ("Error 429, Status: RESOURCE_EXHAUSTED", ErrorKind.RATE_LIMITED),
        ("socket closed", ErrorKind.UNKNOWN),
    ],
)
def test_a_model_error_has_its_kind(detail: str, kind: ErrorKind) -> None:
    assert agent_error(LEAD, stopped(stop()), detail).kind == kind


def test_an_allow_is_named_and_a_rewrite_is_refused() -> None:
    assert encoded(verdict_answer(Allow("note"), STEP)) == '{"decision":"allow"}'
    with pytest.raises(ValueError, match="rewrote"):
        _ = verdict_answer(Allow(updated_input={}), STEP)


@given(st.text(), st.none() | st.text(), st.integers(4, 20))
def test_a_deny_keeps_its_reasons_head(
    reason: str, context: str | None, limit: int
) -> None:
    answer = verdict_answer(Deny(reason, context), limit)
    said = cast("str", answer["reason"])

    assert answer["decision"] == "deny"
    assert (reason if context is None else f"{reason}\n\n{context}").startswith(said)
    assert len(said.encode()) <= limit
    assert said or not (reason or context is not None)


@given(st.lists(st.text()), st.integers(4, 20))
def test_notes_arrive_whole_in_steps_that_fit(notes: list[str], limit: int) -> None:
    flushed = flush(notes, limit, ANSWER)

    assert "".join(injected(flushed.answer)) == "".join(notes)
    assert all(0 < len(step.encode()) <= limit for step in injected(flushed.answer))
    assert flushed.left == ()


@pytest.mark.parametrize("character", ["a", "\N{GRINNING FACE}", "\x01", '"'])
def test_notes_over_one_answer_wait_for_the_next(character: str) -> None:
    waiting = ("first", character * 1_200_000, "last")
    texts: list[str] = []
    rounds = 0
    while waiting:
        flushed = flush(waiting, STEP, ANSWER)
        assert len(encoded(flushed.answer)) <= ANSWER
        assert injected(flushed.answer)
        texts += injected(flushed.answer)
        waiting = flushed.left
        rounds += 1

    assert rounds > 1
    assert "".join(texts) == "first" + character * 1_200_000 + "last"
