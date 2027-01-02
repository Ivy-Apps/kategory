"""The scripted model over HTTP, as agy asks it. Its turns also run on the real
client, in the checks that source scripted-prelude.sh."""

import json
import subprocess
import sys
import time
from collections.abc import Iterator
from http.client import HTTPConnection
from pathlib import Path
from typing import cast

import pytest
from hypothesis import HealthCheck, given, settings
from hypothesis import strategies as st

type Json = None | bool | int | float | str | list[Json] | dict[str, Json]
type Payload = dict[str, Json]

MODEL = Path(__file__).with_name("scripted-model.py")

SHELL: Payload = {"tool": "run_command", "args": {"CommandLine": "true"}}
SCRIPT: Payload = {
    "agents": [
        {"match": "brief-review-lead", "turns": [{"text": "from the review lead"}]},
        {
            "match": "brief-lead",
            "turns": [SHELL, {"text": "LEAD-DONE", "after": "CHILD-REPORT"}],
        },
        {
            "match": "brief-long",
            "turns": [
                {"text": "first", "prompt_tokens": 5000},
                {"fail": "a planted failure"},
            ],
        },
        {"match": "brief-steps", "turns": [{"text": f"turn {n}"} for n in range(5)]},
    ]
}


def user(words: str) -> Payload:
    return {"role": "user", "parts": [{"text": words}]}


def said(words: str) -> Payload:
    return {"role": "model", "parts": [{"text": words}]}


def call() -> Payload:
    """Two tool calls at once, which agy sends back as one content."""
    one: Payload = {"functionCall": {"name": "run_command", "args": {}}}
    return {"role": "model", "parts": [one, one]}


@pytest.fixture
def model(tmp_path: Path) -> Iterator[int]:
    """The port of a scripted model that logs to tmp_path/requests."""
    script, port = tmp_path / "script.json", tmp_path / "port"
    _ = script.write_text(json.dumps(SCRIPT))
    args = [str(port), str(tmp_path / "requests"), str(script)]
    with subprocess.Popen([sys.executable, "-I", str(MODEL), *args]) as server:
        try:
            while not port.exists():
                assert server.poll() is None, "the model did not start"
                time.sleep(0.01)
            yield int(port.read_text())
        finally:
            server.kill()


def test_a_tool_turn_is_a_function_call(model: int) -> None:
    [part] = answered_parts(ask(model, [user("brief-lead")]))

    call = cast("Payload", part["functionCall"])
    assert (call["name"], call["args"]) == ("run_command", {"CommandLine": "true"})


def test_a_later_message_does_not_change_the_agent(model: int) -> None:
    asked = [user("brief-steps"), call(), user("brief-review-lead has reported")]

    assert text(ask(model, asked)) == "turn 1"


def test_a_note_before_the_brief_does_not_hide_the_agent(model: int) -> None:
    asked = [user("a hook's note"), user("brief-steps")]

    assert text(ask(model, asked)) == "turn 0"


def test_the_first_agent_that_matches_answers(model: int) -> None:
    assert text(ask(model, [user("brief-review-lead, of brief-lead")])) == (
        "from the review lead"
    )


@pytest.mark.parametrize(
    "sent",
    [
        pytest.param(
            {"role": "user", "parts": [{"text": "x CHILD-REPORT"}]}, id="message"
        ),
        pytest.param(
            {
                "role": "model",
                "parts": [
                    {
                        "functionResponse": {
                            "name": "run_command",
                            "response": {"output": ["ok\nCHILD-REPORT"]},
                        }
                    }
                ],
            },
            id="joined to a tool result",
        ),
    ],
)
def test_a_turn_waits_until_its_agent_was_told_the_text(
    model: int, sent: Payload
) -> None:
    before: list[Json] = [user("brief-lead"), call()]

    assert text(ask(model, before)) == "WAITING"
    assert text(ask(model, [*before, sent])) == "LEAD-DONE"


def test_the_agents_own_words_do_not_end_its_wait(model: int) -> None:
    asked = [user("brief-lead"), call(), said("I wait for CHILD-REPORT")]

    assert text(ask(model, asked)) == "WAITING"


@settings(
    max_examples=30,
    deadline=None,
    # Safe to share: the model keeps nothing between two requests.
    suppress_health_check=[HealthCheck.function_scoped_fixture],
)
@given(history=st.lists(st.booleans(), max_size=8).filter(lambda h: sum(h) < 5))
def test_only_tool_calls_move_an_agent_to_its_next_turn(
    model: int, history: list[bool]
) -> None:
    turns = [call() if called else said("a text") for called in history]

    assert text(ask(model, [user("brief-steps"), *turns])) == f"turn {sum(history)}"


def test_no_two_answers_share_an_id(model: int) -> None:
    ids = {
        cast("str", ask(model, [user("brief-steps")])[1]["responseId"])
        for _ in range(5)
    }

    assert len(ids) == 5


def test_a_turn_sets_its_prompt_tokens(model: int) -> None:
    _, answer = ask(model, [user("brief-long")])

    assert answer["usageMetadata"] == {
        "promptTokenCount": 5000,
        "cachedContentTokenCount": 300,
        "candidatesTokenCount": 50,
        "thoughtsTokenCount": 20,
        "totalTokenCount": 5070,
    }


@pytest.mark.parametrize(
    ("asked", "why"),
    [
        pytest.param([user("brief-long"), call()], "a planted failure", id="planted"),
        pytest.param(
            [user("a stranger")], "no agent for the brief: a stranger", id="no agent"
        ),
        pytest.param(
            [user("brief-long"), call(), call()],
            "no turn for agent=brief-long tool_calls=2",
            id="no turn",
        ),
    ],
)
def test_a_refusal_says_why(model: int, asked: list[Payload], why: str) -> None:
    status, answer = ask(model, asked)

    assert status == 400
    assert answer["error"] == {
        "code": 400,
        "message": why,
        "status": "INVALID_ARGUMENT",
    }


def test_each_request_is_logged(model: int, tmp_path: Path) -> None:
    shell: Payload = {"name": "run_command", "description": "Runs a command."}
    contents: list[Json] = [user("brief-steps"), said("a text")]

    _ = ask(model, contents, [shell])
    _ = ask(model, [user("a stranger")])

    first, second = (tmp_path / "requests").read_text().splitlines()
    assert json.loads(first) == {
        "model": "gemini-4-neon",
        "brief": "brief-steps",
        "system": "The prose.",
        "contents": contents,
        "tools": [shell],
    }
    assert cast("Payload", json.loads(second))["brief"] == "a stranger"


@pytest.mark.parametrize(
    "turn",
    [
        pytest.param({"text": "x", "until": "y"}, id="an unknown key"),
        pytest.param({"tool": "run_command"}, id="a tool with no args"),
        pytest.param({"after": "x"}, id="a wait for nothing"),
        pytest.param({"fail": "x", "prompt_tokens": 1}, id="usage of no answer"),
    ],
)
def test_a_malformed_turn_ends_the_model_at_start(
    tmp_path: Path, turn: Payload
) -> None:
    script = tmp_path / "script.json"
    _ = script.write_text(json.dumps({"agents": [{"match": "x", "turns": [turn]}]}))
    args = [str(tmp_path / "port"), str(tmp_path / "requests"), str(script)]

    ended = subprocess.run(
        [sys.executable, "-I", str(MODEL), *args],
        capture_output=True,
        text=True,
        timeout=30,
        check=False,
    )

    assert ended.returncode == 1
    assert "ValueError: not a turn" in ended.stderr
    assert not (tmp_path / "port").exists()


def ask(
    port: int, contents: list[Json] | list[Payload], tools: list[Json] | None = None
) -> tuple[int, Payload]:
    """The status and the one JSON value the model answers a request with."""
    connection = HTTPConnection("127.0.0.1", port, timeout=10)
    body = {
        "systemInstruction": {"parts": [{"text": "The "}, {"text": "prose."}]},
        "contents": contents,
        "tools": [{"functionDeclarations": tools or []}],
    }
    path = "/v1beta/models/gemini-4-neon:streamGenerateContent?alt=sse"
    connection.request("POST", path, json.dumps(body))
    response = connection.getresponse()
    answer = response.read().decode().removeprefix("data: ")
    connection.close()
    return response.status, cast("Payload", json.loads(answer))


def answered_parts(answered: tuple[int, Payload]) -> list[Payload]:
    [candidate] = cast("list[Payload]", answered[1]["candidates"])
    return cast("list[Payload]", cast("Payload", candidate["content"])["parts"])


def text(answered: tuple[int, Payload]) -> Json:
    [part] = answered_parts(answered)
    return part["text"]
