"""The probe's scripted Messages API: who asks, which turn it gets, what it saw."""

import json
from http.client import HTTPConnection
from pathlib import Path
from typing import cast

import pytest
from hypothesis import given
from hypothesis import strategies as st
from model import (
    ALLOW,
    AWAIT_COMMAND,
    BLOCK,
    BLOCKED_COMMAND,
    FAILING_COMMAND,
    FAILING_SUBAGENT_MARKER,
    HANDBACK_MESSAGE,
    HANDBACK_TAG,
    ORIGINAL_COMMAND,
    RESUMED_MARKER,
    REWRITE_TAG,
    SPAWN_TAG,
    SUBAGENT_MARKER,
    SUBLEAD_MARKER,
    SUMMARY,
    Json,
    Rejected,
    Speaker,
    Text,
    ToolUse,
    Turn,
    Unscripted,
    reply,
    response,
    seen,
    serve,
)

LEAD_SYSTEM: Json = [{"type": "text", "text": "You are Claude Code."}]
SUBAGENT_SYSTEM: Json = [
    {"type": "text", "text": f"{SUBAGENT_MARKER}: run the turns you are given."}
]
FAILING_SUBAGENT_SYSTEM: Json = [
    {"type": "text", "text": f"{FAILING_SUBAGENT_MARKER}: fail."}
]
SUBLEAD_SYSTEM: Json = [{"type": "text", "text": f"{SUBLEAD_MARKER}: run."}]
RESUMED_SYSTEM: Json = [{"type": "text", "text": f"{RESUMED_MARKER}: run."}]


def conversation(system: Json, turns: int, **extra: Json) -> dict[str, Json]:
    """A request after `turns` tool calls, each answered with a tool result."""
    history: list[Json] = [
        {"role": "user", "content": [{"type": "text", "text": "probe"}]}
    ]
    for turn in range(turns):
        history.append(
            {
                "role": "assistant",
                "content": [
                    {"type": "tool_use", "id": f"t{turn}", "name": "Bash", "input": {}}
                ],
            }
        )
        history.append(
            {
                "role": "user",
                "content": [
                    {"type": "tool_result", "tool_use_id": f"t{turn}", "content": "ok"}
                ],
            }
        )
    return {
        "model": "claude-opus-5-5",
        "system": system,
        "messages": history,
        "stream": True,
        **extra,
    }


def test_the_lead_opens_with_the_command_the_hook_rewrites() -> None:
    assert reply(conversation(LEAD_SYSTEM, 0)) == ToolUse(
        "Bash", {"command": ORIGINAL_COMMAND, "description": ORIGINAL_COMMAND}
    )


def test_the_lead_runs_a_command_that_fails_before_it_spawns() -> None:
    assert reply(conversation(LEAD_SYSTEM, 3)) == ToolUse(
        "Bash", {"command": FAILING_COMMAND, "description": FAILING_COMMAND}
    )


def test_the_lead_then_makes_a_call_the_classifier_blocks() -> None:
    assert reply(conversation(LEAD_SYSTEM, 4)) == ToolUse(
        "Bash", {"command": BLOCKED_COMMAND, "description": BLOCKED_COMMAND}
    )


def test_the_lead_spawns_its_subagent_in_the_foreground() -> None:
    match reply(conversation(LEAD_SYSTEM, 5)):
        case ToolUse("Agent", {"subagent_type": "probe", "run_in_background": False}):
            pass
        case other:
            raise AssertionError(other)


def test_the_lead_then_spawns_the_failing_subagent_in_the_foreground() -> None:
    match reply(conversation(LEAD_SYSTEM, 6)):
        case ToolUse(
            "Agent", {"subagent_type": "probe-failing", "run_in_background": False}
        ):
            pass
        case other:
            raise AssertionError(other)


def test_the_lead_then_spawns_the_subagent_lead_in_the_foreground() -> None:
    match reply(conversation(LEAD_SYSTEM, 7)):
        case ToolUse(
            "Agent", {"subagent_type": "probe-sublead", "run_in_background": False}
        ):
            pass
        case other:
            raise AssertionError(other)


def test_the_lead_ends_in_text_after_the_spawns() -> None:
    assert reply(conversation(LEAD_SYSTEM, 8)) == Text("LEAD-DONE")


def test_a_request_past_the_script_names_its_speaker_and_turn() -> None:
    assert reply(conversation(LEAD_SYSTEM, 9)) == Unscripted(Speaker.LEAD, 9)


def test_the_subagent_lead_resumes_the_agent_its_spawn_result_names() -> None:
    request = conversation(SUBLEAD_SYSTEM, 0)
    request["messages"] = [
        {"role": "user", "content": "probe"},
        {"role": "assistant", "content": [{"type": "tool_use", "id": "t0"}]},
        {
            "role": "user",
            "content": [
                {
                    "type": "tool_result",
                    "tool_use_id": "t0",
                    "content": [{"type": "text", "text": "done\nagentId: a1b2c3 (use"}],
                }
            ],
        },
    ]
    match reply(request):
        case ToolUse("SendMessage", {"to": "a1b2c3", "message": str()}):
            pass
        case other:
            raise AssertionError(other)


def test_the_subagent_lead_awaits_inside_its_turn_then_hands_back() -> None:
    assert reply(conversation(SUBLEAD_SYSTEM, 2)) == ToolUse(
        "Bash", {"command": AWAIT_COMMAND, "description": AWAIT_COMMAND}
    )
    match reply(conversation(SUBLEAD_SYSTEM, 3)):
        case ToolUse("SubagentHandback", {"message": str()}):
            pass
        case other:
            raise AssertionError(other)


def test_the_resumed_subagent_ends_in_text_once_then_hands_back() -> None:
    turns = [reply(conversation(RESUMED_SYSTEM, turn)) for turn in range(3)]
    match turns:
        case [
            ToolUse("SubagentHandback", {}),
            Text(),
            ToolUse("SubagentHandback", {}),
        ]:
            pass
        case other:
            raise AssertionError(other)


def test_the_subagent_is_told_apart_by_the_marker_in_its_system_prompt() -> None:
    assert reply(conversation(SUBAGENT_SYSTEM, 0)) == ToolUse(
        "Bash", {"command": "pwd", "description": "pwd"}
    )


@given(st.integers(min_value=0, max_value=8))
def test_the_failing_subagent_is_rejected_at_every_turn(turns: int) -> None:
    assert isinstance(reply(conversation(FAILING_SUBAGENT_SYSTEM, turns)), Rejected)


def test_the_subagent_makes_a_call_the_classifier_blocks() -> None:
    assert reply(conversation(SUBAGENT_SYSTEM, 3)) == ToolUse(
        "Bash", {"command": BLOCKED_COMMAND, "description": BLOCKED_COMMAND}
    )


def test_the_subagent_ends_by_handing_back() -> None:
    match reply(conversation(SUBAGENT_SYSTEM, 4)):
        case ToolUse("SubagentHandback", {"message": str()}):
            pass
        case other:
            raise AssertionError(other)


def classifier(judged: dict[str, str]) -> dict[str, Json]:
    """Auto mode's local classifier request as Claude Code 2.1.348 sends it:
    the transcript one JSON line per entry, the call it judges last, then the
    ask for a verdict tag, with no stop sequence."""
    return {
        "model": "claude-opus-5-5",
        "system": LEAD_SYSTEM,
        "messages": [
            {
                "role": "user",
                "content": [
                    {"type": "text", "text": "<transcript>\n"},
                    {"type": "text", "text": '{"user":"probe"}\n{"Bash":"pwd"}\n'},
                    {"type": "text", "text": json.dumps(judged) + "\n"},
                    {"type": "text", "text": "</transcript>\n"},
                    {"type": "text", "text": "Respond with <severity>N</severity>."},
                ],
            }
        ],
    }


SCRIPTED_SPAWN = {"Agent": f"(probe): Run the probe. {SPAWN_TAG}"}
SCRIPTED_HANDBACK = {
    "SubagentHandback": f"hand-back to the agent that spawned this one: {HANDBACK_MESSAGE} {HANDBACK_TAG}"
}


@pytest.mark.parametrize("judged", [SCRIPTED_SPAWN, SCRIPTED_HANDBACK])
def test_the_classifier_allows_a_call_the_script_issued(judged: dict[str, str]) -> None:
    request = classifier(judged)

    assert (reply(request), seen(request).blocked) == (ALLOW, None)


@pytest.mark.parametrize(
    "judged",
    [
        {"Bash": "rm -rf /"},
        {"Agent": "(probe): Do something else."},
        {"Write": f"(probe): Run the probe. {SPAWN_TAG}"},
    ],
)
def test_the_classifier_blocks_a_call_no_script_issued_and_names_it(
    judged: dict[str, str],
) -> None:
    request = classifier(judged)

    assert (reply(request), seen(request).blocked) == (BLOCK, json.dumps(judged))


def test_the_classifier_blocks_the_scripted_blocked_call_as_an_expected_one() -> None:
    request = classifier({"Bash": BLOCKED_COMMAND})

    assert (reply(request), seen(request).blocked) == (BLOCK, None)


def test_a_summary_request_is_the_compactor_even_with_a_system_note_last() -> None:
    request = conversation(LEAD_SYSTEM, 4)
    request["messages"] = [
        *as_list(request["messages"]),
        {
            "role": "user",
            "content": [{"type": "text", "text": "Reply with a <summary> block."}],
        },
        {"role": "system", "content": "Another Claude session sent a message."},
    ]

    assert reply(request) == SUMMARY


def test_seen_lists_the_tools_offered() -> None:
    request = conversation(
        SUBAGENT_SYSTEM, 0, tools=[{"name": "Bash"}, {"name": "SubagentHandback"}]
    )

    assert seen(request).tools == ["Bash", "SubagentHandback"]


def test_a_witness_counts_only_in_what_is_new_since_the_last_turn() -> None:
    request = conversation(LEAD_SYSTEM, 2)
    history = as_list(request["messages"])
    history[2] = {
        "role": "user",
        "content": [{"type": "tool_result", "content": REWRITE_TAG}],
    }
    history[-1] = {
        "role": "user",
        "content": [
            {
                "type": "tool_result",
                "content": [{"type": "text", "text": f"report {HANDBACK_TAG}"}],
            }
        ],
    }

    assert seen(request).witnesses == [HANDBACK_TAG]


turns = st.one_of(
    st.builds(Text, st.text()),
    st.builds(
        ToolUse,
        st.text(min_size=1),
        st.dictionaries(st.text(), st.one_of(st.text(), st.booleans(), st.integers())),
    ),
)


@given(turns)
def test_the_stream_carries_the_same_message_as_the_plain_reply(turn: Turn) -> None:
    _, plain = response(turn, {"model": "m", "stream": False}, "1")
    content_type, streamed = response(turn, {"model": "m", "stream": True}, "1")

    assert content_type == "text/event-stream"
    assert assemble(streamed.decode()) == json.loads(plain)


def test_serve_logs_the_whole_request_and_sends_the_reply_it_is_given(
    tmp_path: Path,
) -> None:
    log = tmp_path / "requests.jsonl"
    request = conversation(LEAD_SYSTEM, 1, stream=False, metadata={"user_id": "u"})
    server = serve(log, lambda asked: Text(f"for {asked['model']}"))

    try:
        mock = HTTPConnection("127.0.0.1", server.server_port, timeout=30)
        mock.request("POST", "/v1/messages", json.dumps(request))
        answer = cast("dict[str, Json]", json.loads(mock.getresponse().read()))
        mock.close()
    finally:
        server.shutdown()

    assert answer["content"] == [{"type": "text", "text": "for claude-opus-5-5"}]
    assert [json.loads(line) for line in log.read_text().splitlines()] == [request]


def assemble(sse: str) -> Json:
    """The client's side of the stream: the message with each block's deltas applied."""
    events: list[Json] = [
        json.loads(line.removeprefix("data: "))
        for line in sse.splitlines()
        if line.startswith("data: ")
    ]
    message: dict[str, Json] = {}
    blocks: list[dict[str, Json]] = []
    partial = ""
    for event in events:
        match event:
            case {"type": "message_start", "message": dict() as start}:
                message = start
            case {"type": "content_block_start", "content_block": dict() as block}:
                blocks.append(block)
            case {
                "type": "content_block_delta",
                "delta": {"type": "text_delta", "text": str(piece)},
            }:
                blocks[-1] = {**blocks[-1], "text": f"{blocks[-1].get('text')}{piece}"}
            case {
                "type": "content_block_delta",
                "delta": {"type": "input_json_delta", "partial_json": str(part)},
            }:
                partial += part
            case {"type": "content_block_stop"} if partial:
                blocks[-1] = {**blocks[-1], "input": cast("Json", json.loads(partial))}
            case {"type": "message_delta", "delta": dict() as delta}:
                message = {**message, **delta}
            case _:
                pass
    content: list[Json] = [*blocks]
    return {**message, "content": content}


def as_list(value: Json) -> list[Json]:
    assert isinstance(value, list)
    return value
