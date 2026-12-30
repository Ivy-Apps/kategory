"""probe-hooks.py on its command line, over a tap and transcripts as a run of
agy leaves them. The real ones: checks.probe-antigravity-hooks."""

import json
import subprocess
import sys
from pathlib import Path

import pytest

type Json = None | bool | int | float | str | list[Json] | dict[str, Json]

PROBE = Path(__file__).with_name("probe-hooks.py")
VOCABULARY = ["sessionStart", "agentStop", "sessionEnded"]


def test_a_run_with_each_event_and_each_answer_passes(tmp_path: Path) -> None:
    lead = transcript(tmp_path, "lead", stored("a"), stored("b"))
    child = transcript(tmp_path, "child", stored("c"))

    done = probe(
        tmp_path, started(), stop(lead, told("a"), told("b")), stop(child, told("c"))
    )

    assert (done.returncode, done.stderr) == (0, "")


def test_rows_an_agent_sends_again_count_once(tmp_path: Path) -> None:
    lead = transcript(tmp_path, "lead", stored("a"), stored("b"))

    done = probe(
        tmp_path, started(), stop(lead, told("a")), stop(lead, told("a"), told("b"))
    )

    assert (done.returncode, done.stderr) == (0, "")


def test_an_event_that_never_came_fails_naming_it(tmp_path: Path) -> None:
    lead = transcript(tmp_path, "lead", stored("a"))

    done = probe(tmp_path, stop(lead, told("a")))

    assert done.returncode == 1
    assert "missing ['sessionStart'], unexpected []" in done.stderr


def test_an_event_agy_is_said_not_to_have_fails_when_it_comes(tmp_path: Path) -> None:
    lead = transcript(tmp_path, "lead", stored("a"))

    done = probe(
        tmp_path, started(), stop(lead, told("a")), hook({"event": "sessionEnded"})
    )

    assert done.returncode == 1
    assert "missing [], unexpected ['sessionEnded']" in done.stderr


def test_an_event_only_another_program_got_is_missing(tmp_path: Path) -> None:
    lead = transcript(tmp_path, "lead", stored("a"))
    guard: Json = {"command": ["/bin/guard"], "input": '{"event": "sessionStart"}'}

    done = probe(tmp_path, guard, stop(lead, told("a")))

    assert done.returncode == 1
    assert "missing ['sessionStart']" in done.stderr


def test_an_answer_with_no_row_fails(tmp_path: Path) -> None:
    lead = transcript(tmp_path, "lead", stored("a"), stored("b"))

    assert_usage_differs(probe(tmp_path, started(), stop(lead, told("a"))))


def test_a_row_with_no_answer_fails(tmp_path: Path) -> None:
    lead = transcript(tmp_path, "lead", stored("a"))

    assert_usage_differs(probe(tmp_path, started(), stop(lead, told("a"), told("b"))))


@pytest.mark.parametrize(
    "field", ["input_tokens", "cache_read_input_tokens", "output_tokens"]
)
def test_a_row_with_other_tokens_fails(tmp_path: Path, field: str) -> None:
    lead = transcript(tmp_path, "lead", stored("a"))

    assert_usage_differs(probe(tmp_path, started(), stop(lead, told("a") | {field: 1})))


def test_a_row_in_another_agents_conversation_fails(tmp_path: Path) -> None:
    lead = transcript(tmp_path, "lead", stored("a"))
    child = transcript(tmp_path, "child", stored("b"))

    assert_usage_differs(
        probe(tmp_path, started(), stop(lead, told("a"), told("b")), stop(child))
    )


def test_a_run_whose_transcripts_hold_no_answer_fails(tmp_path: Path) -> None:
    lead = transcript(tmp_path, "lead")

    done = probe(tmp_path, started(), stop(lead))

    assert done.returncode == 1
    assert "holds an answer" in done.stderr


def assert_usage_differs(done: subprocess.CompletedProcess[str]) -> None:
    assert done.returncode == 1
    assert "the usage rows are not the transcripts' answers" in done.stderr


def told(answer: str) -> dict[str, Json]:
    """A usage row of the kernel's."""
    return {
        "request_id": answer,
        "input_tokens": 700,
        "cache_read_input_tokens": 300,
        "output_tokens": 70,
    }


def stored(answer: str) -> Json:
    """The same answer in agy's transcript."""
    return {
        "type": "PLANNER_RESPONSE",
        "response_id": answer,
        "input_tokens": 700,
        "cache_read_tokens": 300,
        "output_tokens": 70,
    }


def transcript(tmp_path: Path, conversation: str, *answers: Json) -> Path:
    """A conversation's file, its brief before the answers."""
    logs = tmp_path / "state/brain" / conversation / ".system_generated/logs"
    logs.mkdir(parents=True)
    file = logs / "transcript_full.jsonl"
    rows: list[Json] = [{"type": "USER_INPUT", "content": "the brief"}, *answers]
    _ = file.write_text("".join(json.dumps(row) + "\n" for row in rows))
    return file


def started() -> Json:
    return hook({"event": "sessionStart"})


def stop(transcript: Path, *rows: Json) -> Json:
    return hook(
        {
            "event": "agentStop",
            "transcript_path": str(transcript),
            "requests": list(rows),
        }
    )


def hook(event: Json) -> Json:
    """The tap's line for a hook of the kernel's."""
    return {"command": ["/bin/state-hook", "a-hook"], "input": json.dumps(event)}


def probe(tmp_path: Path, *lines: Json) -> subprocess.CompletedProcess[str]:
    tap = tmp_path / "hooks.tap"
    _ = tap.write_text("".join(json.dumps(line) + "\n" for line in lines))
    state, vocabulary = str(tmp_path / "state"), json.dumps(VOCABULARY)
    return subprocess.run(
        [sys.executable, "-I", str(PROBE), str(tap), state, vocabulary],
        capture_output=True,
        text=True,
        check=False,
    )
