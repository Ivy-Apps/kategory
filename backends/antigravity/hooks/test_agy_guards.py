"""The hooks end to end, as antigravity-kategory deploys them: agy's payloads
through the built translator and the profile's manifest, so this backend's
guards, the shared ones and the real `state-hook`, on a run store of the test's
own."""

import json
import os
import subprocess
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import cast

import pytest
from agent_hook import Json, JsonObject
from agy_payloads import (
    CHILD_ID,
    LEAD_ID,
    SHELL,
    answer_row,
    answered,
    config,
    post_tool,
    pre_tool,
    profile_config,
    run_translator,
    session_start,
    spawn_result,
    stop,
    told,
    transcript_log,
)


@dataclass(frozen=True)
class Run:
    """An engineer's run that waits for the implementer of its one slice."""

    config_file: Path
    repo: Path
    id: str

    def spawn(self, role: str) -> JsonObject:
        """What agy is answered when the engineer starts a `role`."""
        args = spawn_args(role)
        return self.answered(pre_tool("invoke_subagent", args), "engineer")

    def answered(self, payload: JsonObject, role: str) -> JsonObject:
        return answered(self.config_file, payload | {"cwd": str(self.repo)}, role)

    def logged(self, kind: str) -> list[dict[str, Json]]:
        """The data of the run's events of this type."""
        lines = state(self.repo, "dump", self.id).splitlines()
        events = [cast("dict[str, Json]", json.loads(line)) for line in lines]
        return [
            cast("dict[str, Json]", event["data"])
            for event in events
            if event["type"] == kind
        ]


@pytest.fixture(autouse=True)
def own_state(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    """Never the store or the session of whoever runs the tests."""
    monkeypatch.setenv("HOME", str(tmp_path / "home"))
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path / "state-home"))
    for name in ("STATE_SESSION", "STATE_SPAWNER", "STATE_CONTINUER", "AGENT_RELAY"):
        monkeypatch.delenv(name, raising=False)


@pytest.fixture
def run(tmp_path: Path) -> Run:
    repo = tmp_path / "repo"
    repo.mkdir()
    git(repo, "init", "-q", "-b", "feature")
    git(repo, "commit", "-q", "--allow-empty", "-m", "base")
    printed = state(repo, "init", "--notes", str(tmp_path / "notes"))
    engineers = Run(config(tmp_path), repo, printed.split()[1])
    # The hook binds the session to the run by what `state init` printed.
    ran = post_tool("run_command", {"CommandLine": "state init"}, printed)
    _ = engineers.answered(ran, "engineer")
    for step in (
        ("record", "fuel.set", "low"),
        ("override", "slice", "a test starts here"),
        ("slice", "add", "s1", "Build it"),
        ("record", "slice.done"),
        ("slice", "spawned", "s1"),
    ):
        _ = state(repo, *step)
    return engineers


# ---- Spawns and hand-backs in the real kernel --------------------------------


def test_only_a_spawn_the_role_may_make_is_recorded(run: Run) -> None:
    refused = run.spawn("reviewer")

    assert refused["decision"] == "deny"
    assert "may not start the subagent reviewer" in cast("str", refused["reason"])
    assert run.logged("span_started") == []

    assert run.spawn("implementer") == {"decision": "allow"}
    assert [span["agent_role"] for span in run.logged("span_started")] == [
        "implementer"
    ]


def test_a_refused_hand_back_continues_once_and_the_next_is_recorded_whole(
    run: Run, tmp_path: Path
) -> None:
    report = "READY the parser\n" + 'Its proof: naïve café 🧪 \\ "quoted"\n' * 2_000
    log = tmp_path / "log.jsonl"
    _ = run.spawn("implementer")
    _ = run.answered(session_start(CHILD_ID), "implementer")
    started = post_tool("invoke_subagent", spawn_args("implementer"), spawn_result())
    _ = run.answered(started, "engineer")

    _ = log.write_bytes(transcript_log(answer_row(step=2, text="All green.")))
    first = run.answered(ended(log), "implementer")

    assert first["decision"] == "continue"
    assert "Hand back again" in cast("str", first["reason"])
    assert run.logged("span_ended") == []

    rows = (answer_row(step=2, text="All green."), answer_row(step=4, text=report))
    _ = log.write_bytes(transcript_log(*rows))
    second = run.answered(ended(log, continuing=True), "implementer")

    assert second == {}
    [end] = run.logged("span_ended")
    assert (end["status_code"], end["handback"]) == ("ok", report)


# ---- The read guard ----------------------------------------------------------


def test_a_made_up_offset_does_not_hide_a_whole_file_read(tmp_path: Path) -> None:
    big = tmp_path / "big.txt"
    _ = big.write_text("a line\n" * 10_000)
    read = pre_tool("read_file", {"Path": str(big), "offset": 1_000_000})

    answer = answered(config(tmp_path), read)

    assert answer["decision"] == "deny"
    assert "this Read takes 70000 bytes" in cast("str", answer["reason"])


# ---- A guard that breaks -----------------------------------------------------


def test_a_crashed_guard_allows_and_the_agent_is_told_next(tmp_path: Path) -> None:
    config_file = with_guard_code(tmp_path, "antigravity-secret", "exit(2)")

    assert answered(config_file, SHELL) == {"decision": "allow"}
    assert told(config_file) == ["hook antigravity-secret: exit 2: "]
    assert told(config_file) == []


def test_a_guard_that_prints_invalid_utf8_never_allows(tmp_path: Path) -> None:
    code = "import sys; sys.stdout.buffer.write(b'\\xff')"
    config_file = with_guard_code(tmp_path, "antigravity-secret", code)

    done = run_translator(config_file, "PreToolUse", json.dumps(SHELL))

    assert (done.returncode, done.stdout) == (1, "")
    assert "UnicodeDecodeError" in done.stderr


# ---- What the tests share ----------------------------------------------------


def spawn_args(role: str) -> JsonObject:
    return {"TypeName": role, "Prompt": "Slice: s1\nBuild it"}


def ended(log: Path, *, continuing: bool = False) -> JsonObject:
    """The child's Stop, its transcript in `log`."""
    return stop(CHILD_ID, continuing=continuing) | {"transcriptPath": str(log)}


def with_guard_code(folder: Path, name: str, code: str) -> Path:
    """The profile's hooks, the guard `name` running `code` in its place."""
    text = Path(cast("str", profile_config()["manifest"])).read_text()
    manifest = cast("JsonObject", json.loads(text))
    guards = cast("list[JsonObject]", manifest["beforeTool"])
    others = [guard for guard in guards if guard["name"] != name]
    [guard] = [guard for guard in guards if guard["name"] == name]
    command: JsonObject = {"command": [sys.executable, "-c", code]}
    changed: JsonObject = {"beforeTool": [guard | command, *others]}
    return config(folder, manifest | changed)


def state(repo: Path, *argv: str) -> str:
    """The real `state` as the engineer's shell runs it; what it printed."""
    done = subprocess.run(
        [os.environ["STATE"], *argv],
        cwd=repo,
        env=os.environ | {"STATE_SESSION": LEAD_ID},
        capture_output=True,
        text=True,
        check=False,
    )
    assert done.returncode == 0, done.stderr
    return done.stdout


def git(repo: Path, *argv: str) -> None:
    who = ("-c", "user.name=t", "-c", "user.email=t@t")
    _ = subprocess.run(["git", *who, *argv], cwd=repo, check=True)
