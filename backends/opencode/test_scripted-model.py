"""The scripted model's captures, over HTTP as OpenCode asks it. Its turns run on
the real client, in checks.opencode-headless."""

import json
import subprocess
import sys
import time
from collections.abc import Iterator
from http.client import HTTPConnection
from pathlib import Path
from typing import cast

import pytest

type Json = None | bool | int | float | str | list[Json] | dict[str, Json]
type Payload = dict[str, Json]

MODEL = Path(__file__).with_name("scripted-model.py")

SENT: Json = [{"owner": "brief", "text": "Capture role/toy."}]
SCRIPT: Json = {
    "agents": [
        {
            "model": "worker",
            "match": "Capture role/toy.",
            "turns": [{"tool": "shell", "args": {}}, {"text": "done"}],
            "capture": {"flavor": "toy-flavor", "name": "role/toy", "sent": SENT},
        }
    ]
}

BRIEF: Payload = {"role": "user", "content": "Capture role/toy."}
SHELL: Payload = {
    "type": "function",
    "function": {
        "name": "shell",
        "description": "Runs a command.",
        "parameters": {"type": "object"},
    },
}


@pytest.fixture
def model(tmp_path: Path) -> Iterator[int]:
    """The port of a scripted model that writes its captures in tmp_path."""
    script, port = tmp_path / "script.json", tmp_path / "port"
    _ = script.write_text(json.dumps(SCRIPT))
    args = [str(port), str(tmp_path / "requests"), str(script), str(tmp_path)]
    with subprocess.Popen([sys.executable, "-I", str(MODEL), *args]) as server:
        try:
            while not port.exists():
                assert server.poll() is None, "the model did not start"
                time.sleep(0.01)
            yield int(port.read_text())
        finally:
            server.kill()


def test_a_capture_holds_all_the_agent_received(model: int, tmp_path: Path) -> None:
    bare: Payload = {"type": "function", "function": {"name": "bare"}}
    messages: list[Json] = [
        {"role": "system", "content": "The prose."},
        {
            "role": "user",
            "content": [
                {"type": "text", "text": "A rule."},
                {"type": "text", "text": "Capture role/toy."},
            ],
        },
        {"role": "assistant", "content": None, "tool_calls": []},
        {"role": "tool", "tool_call_id": "call_shell", "content": "a result"},
        {"role": "system", "content": "A late rule."},
    ]

    assert post(model, messages, [SHELL, bare]) == 200

    assert capture(tmp_path) == {
        "flavor": "toy-flavor",
        "name": "role/toy",
        "system": ["The prose.", "A late rule."],
        "messages": [
            {"role": "user", "text": "A rule."},
            {"role": "user", "text": "Capture role/toy."},
            {"role": "tool", "text": "a result"},
        ],
        "tools": [
            {
                "name": "shell",
                "description": "Runs a command.",
                "schema": {"type": "object"},
            },
            {"name": "bare", "description": None, "schema": None},
        ],
        "sent": SENT,
    }


def test_a_later_request_replaces_the_earlier_ones_capture(
    model: int, tmp_path: Path
) -> None:
    assert post(model, [BRIEF], [SHELL]) == 200
    assert post(model, [BRIEF, {"role": "tool", "content": "a result"}], [SHELL]) == 200

    assert capture(tmp_path)["messages"] == [
        {"role": "user", "text": "Capture role/toy."},
        {"role": "tool", "text": "a result"},
    ]


def test_a_part_that_is_not_text_is_refused_and_not_captured(
    model: int, tmp_path: Path
) -> None:
    image: Payload = {"type": "image_url", "image_url": {"url": "data:,"}}

    status = post(model, [BRIEF, {"role": "user", "content": [image]}], [SHELL])

    assert status == 400
    assert not (tmp_path / "role/toy.json").exists()


def test_a_title_request_is_not_captured(model: int, tmp_path: Path) -> None:
    title: Payload = {"role": "system", "content": "You write a session's title."}

    assert post(model, [title, BRIEF], []) == 200

    assert not (tmp_path / "role/toy.json").exists()


def post(port: int, messages: list[Json], tools: list[Json]) -> int:
    """The status the model answers a request with."""
    connection = HTTPConnection("127.0.0.1", port, timeout=10)
    body = {"model": "worker", "messages": messages, "tools": tools}
    connection.request("POST", "/v1/chat/completions", json.dumps(body))
    status = connection.getresponse().status
    connection.close()
    return status


def capture(captures: Path) -> Payload:
    return cast("Payload", json.loads((captures / "role/toy.json").read_text()))
