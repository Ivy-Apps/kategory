"""The probe's compare: a healthy run's record is free of ids, paths and timings,
and a client that breaks the contract shows in the diff. The run itself needs
the real `claude`: `just probe-agents-hooks`."""

import json
from dataclasses import replace
from enum import Enum, auto
from pathlib import Path
from typing import cast

import pytest
from hypothesis import given
from hypothesis import strategies as st
from model import (
    BLOCKED_COMMAND,
    FAILING_COMMAND,
    HANDBACK_TAG,
    ORIGINAL_COMMAND,
    REWRITE_TAG,
    SPAWN_TAG,
    Json,
    Payload,
)
from probe import (
    Logs,
    RequestIds,
    diff,
    event,
    exporting_to,
    record,
    requests_seen,
    rewrite,
    transcript_request,
    with_line_0,
)

LEAD_TOOLS: list[Json] = ["Agent", "Bash", "Read", "Write"]
REPO = Path("/probe/repo")


class Breakage(Enum):
    """The ways a newer client could break the contract the hooks rely on."""

    RENAMED_HANDBACK = auto()
    UNTAGGED_SUBAGENT = auto()
    IGNORED_UPDATED_INPUT = auto()
    REWORDED_EXIT_CODE = auto()
    UNEXPORTED_REQUEST = auto()
    EXPORTED_UNDER_ANOTHER_AGENT = auto()


def healthy_run(
    repo: Path = REPO,
    session: str = "session-1",
    agent_id: str = "agent-1",
    duration: int = 5,
    breaks: Breakage | None = None,
) -> Logs:
    """What Claude Code 2.1.314 sends for the probe's script, cut to one call
    of each kind, or broken the way `breaks` says."""
    sub = str(repo / "sub")
    honours_updated_input = breaks is not Breakage.IGNORED_UPDATED_INPUT
    handback_tool = (
        "ReportBack" if breaks is Breakage.RENAMED_HANDBACK else "SubagentHandback"
    )
    ran = f"echo {REWRITE_TAG}" if honours_updated_input else ORIGINAL_COMMAND
    exit_line = (
        "Command failed with exit code 1"
        if breaks is Breakage.REWORDED_EXIT_CODE
        else "Exit code 1"
    )
    subagent: Payload = (
        {}
        if breaks is Breakage.UNTAGGED_SUBAGENT
        else {"agent_id": agent_id, "agent_type": "probe"}
    )

    def call(
        event: str,
        tool: str,
        tool_input: Json,
        cwd: str,
        response: Json = None,
        **extra: Json,
    ) -> Payload:
        post: Payload = (
            {"tool_response": response, "duration_ms": duration}
            if event == "PostToolUse"
            else {}
        )
        return {
            "hook_event_name": event,
            "session_id": session,
            "transcript_path": f"{repo}/{session}.jsonl",
            "cwd": cwd,
            "pwd": cwd,
            "tool_name": tool,
            "tool_input": tool_input,
            "tool_use_id": f"toolu-{session}",
            **post,
            **extra,
        }

    def start(source: str) -> Payload:
        return {
            "hook_event_name": "SessionStart",
            "session_id": session,
            "cwd": str(repo),
            "pwd": str(repo),
            "source": source,
        }

    hooks = [
        start("startup"),
        call("PreToolUse", "Bash", {"command": ORIGINAL_COMMAND}, str(repo)),
        call(
            "PostToolUse",
            "Bash",
            {"command": ran},
            str(repo),
            {"stdout": ran.removeprefix("echo "), "stderr": ""},
        ),
        call(
            "PostToolUse",
            "Bash",
            {"command": "cd sub"},
            sub,
            {"stdout": "", "stderr": ""},
        ),
        call(
            "PostToolUse",
            "Bash",
            {"command": "pwd"},
            sub,
            {"stdout": sub, "stderr": ""},
            **subagent,
        ),
        call(
            "PostToolUseFailure",
            "Bash",
            {"command": FAILING_COMMAND},
            sub,
            error=f"{exit_line}\n/bin/bash: line 1: cd: missing: No such file or directory",
            is_interrupt=False,
            duration_ms=duration,
        ),
        call(
            "PreToolUse", handback_tool, {"message": "PROBE-HANDBACK"}, sub, **subagent
        ),
        call(
            "PostToolUse",
            "Agent",
            {"prompt": f"Run the probe. {SPAWN_TAG}"},
            sub,
            {"agentId": agent_id, "totalDurationMs": duration},
        ),
        start("resume"),
        start("compact"),
    ]
    requests: list[Payload] = [
        {"speaker": "lead", "tools": LEAD_TOOLS, "witnesses": []},
        {
            "speaker": "lead",
            "tools": LEAD_TOOLS,
            "witnesses": [REWRITE_TAG] if honours_updated_input else [],
        },
        {"speaker": "classifier", "tools": [], "witnesses": [], "blocked": None},
        {
            "speaker": "subagent",
            "tools": ["Bash", handback_tool],
            "witnesses": [SPAWN_TAG],
        },
        {"speaker": "lead", "tools": LEAD_TOOLS, "witnesses": [HANDBACK_TAG]},
    ]
    lead_request = RequestIds(f"req-{session}-lead", session, None)
    subagent_request = RequestIds(f"req-{session}-sub", session, agent_id)
    transcript = [lead_request, subagent_request]
    match breaks:
        case Breakage.UNEXPORTED_REQUEST:
            otel = [subagent_request]
        case Breakage.EXPORTED_UNDER_ANOTHER_AGENT:
            otel = [
                lead_request,
                replace(subagent_request, agent_id=f"{agent_id}-other"),
            ]
        case (
            None
            | Breakage.RENAMED_HANDBACK
            | Breakage.UNTAGGED_SUBAGENT
            | Breakage.IGNORED_UPDATED_INPUT
            | Breakage.REWORDED_EXIT_CODE
        ):
            # A request no transcript names, as auto mode's classifier's.
            otel = [*transcript, RequestIds(f"req-{session}-classifier", session, None)]
    return Logs(repo, hooks, requests, transcript, otel)


names = st.text(alphabet="abcdef0123456789-", min_size=1, max_size=12)


@given(names, names, names, st.integers(min_value=0, max_value=10**6))
def test_two_healthy_runs_give_the_same_record(
    repo: str, session: str, agent_id: str, duration: int
) -> None:
    assert (
        diff(
            record(healthy_run()),
            record(
                healthy_run(Path("/probe") / repo / "repo", session, agent_id, duration)
            ),
        )
        == []
    )


@given(st.data())
def test_where_a_stop_failure_lands_among_the_events_leaves_the_record_alone(
    data: st.DataObject,
) -> None:
    run = healthy_run()
    failure: Payload = {
        "hook_event_name": "StopFailure",
        "cwd": str(REPO),
        "pwd": str(REPO),
        "agent_type": "probe-failing",
    }

    def landed_at(index: int) -> Logs:
        return replace(run, hooks=[*run.hooks[:index], failure, *run.hooks[index:]])

    positions = st.integers(min_value=0, max_value=len(run.hooks))
    assert (
        diff(
            record(landed_at(data.draw(positions))),
            record(landed_at(data.draw(positions))),
        )
        == []
    )


def test_a_renamed_handback_tool_fails_the_compare() -> None:
    removed, added = changed(healthy_run(breaks=Breakage.RENAMED_HANDBACK))

    assert '"SubagentHandback"' in removed
    assert '"ReportBack"' in added


def test_a_subagent_without_its_agent_id_fails_the_compare() -> None:
    removed, _ = changed(healthy_run(breaks=Breakage.UNTAGGED_SUBAGENT))

    assert '"agent_id"' in removed


def test_an_ignored_updated_input_fails_the_compare() -> None:
    removed, _ = changed(healthy_run(breaks=Breakage.IGNORED_UPDATED_INPUT))

    assert f'"command": "echo {REWRITE_TAG}"' in removed
    assert f'"{REWRITE_TAG}"' in removed


def test_a_reworded_exit_code_line_fails_the_compare() -> None:
    removed, added = changed(healthy_run(breaks=Breakage.REWORDED_EXIT_CODE))

    assert '"error_first_line": "Exit code 1"' in removed
    assert '"error_first_line": "Command failed with exit code 1"' in added


def test_a_request_with_no_usage_row_fails_the_compare() -> None:
    removed, added = changed(healthy_run(breaks=Breakage.UNEXPORTED_REQUEST))

    assert '"one row": 1' in removed
    assert '"0 rows": 1' in added


def test_a_usage_row_under_another_agent_fails_the_compare() -> None:
    _, added = changed(healthy_run(breaks=Breakage.EXPORTED_UNDER_ANOTHER_AGENT))

    assert '"one row, another agent": 1' in added


def test_the_settings_export_to_the_probes_port_on_the_shipped_path() -> None:
    settings: Payload = {
        "hooks": {},
        "env": {
            "OTEL_LOGS_EXPORTER": "otlp",
            "OTEL_EXPORTER_OTLP_LOGS_ENDPOINT": "http://127.0.0.1:4318/v1/logs",
        },
    }

    assert exporting_to(40123, settings) == {
        "hooks": {},
        "env": {
            "OTEL_LOGS_EXPORTER": "otlp",
            "OTEL_EXPORTER_OTLP_LOGS_ENDPOINT": "http://127.0.0.1:40123/v1/logs",
        },
    }


def test_a_transcript_line_names_its_request_session_and_agent() -> None:
    line: Payload = {
        "requestId": "req-1",
        "sessionId": "session-1",
        "agentId": "agent-1",
        "message": {"model": "claude-opus-5-5"},
    }

    lead = {key: value for key, value in line.items() if key != "agentId"}

    assert transcript_request(line) == RequestIds("req-1", "session-1", "agent-1")
    assert transcript_request(lead) == RequestIds("req-1", "session-1", None)


def test_a_line_claude_code_wrote_itself_names_no_request() -> None:
    line: Payload = {
        "requestId": "req-1",
        "sessionId": "session-1",
        "message": {"model": "<synthetic>"},
    }

    assert transcript_request(line) is None


def test_a_subagent_cwd_is_relative_to_the_repo() -> None:
    events = as_list(as_dict(record(healthy_run()))["events"])

    assert as_dict(events[4])["cwd"] == "sub"
    assert as_dict(events[4])["stdout"] == "<repo>/sub"


def test_the_hook_rewrites_the_probed_bash_command_keeping_its_other_fields() -> None:
    payload: Payload = {
        "hook_event_name": "PreToolUse",
        "tool_name": "Bash",
        "tool_input": {"command": ORIGINAL_COMMAND, "description": "say it"},
    }

    assert rewrite(payload) == {
        "hookSpecificOutput": {
            "hookEventName": "PreToolUse",
            "updatedInput": {"command": f"echo {REWRITE_TAG}", "description": "say it"},
        }
    }


def test_the_hook_tags_the_spawn_prompt_and_the_handback_message() -> None:
    spawn: Payload = {
        "hook_event_name": "PreToolUse",
        "tool_name": "Agent",
        "tool_input": {"prompt": "go"},
    }
    handback: Payload = {
        "hook_event_name": "PreToolUse",
        "tool_name": "SubagentHandback",
        "tool_input": {"message": "done"},
    }

    assert updated(rewrite(spawn)) == {"prompt": f"go {SPAWN_TAG}"}
    assert updated(rewrite(handback)) == {"message": f"done {HANDBACK_TAG}"}


def test_the_hook_leaves_any_other_call_alone() -> None:
    other: Payload = {
        "hook_event_name": "PreToolUse",
        "tool_name": "Bash",
        "tool_input": {"command": "pwd"},
    }
    after: Payload = {
        "hook_event_name": "PostToolUse",
        "tool_name": "Agent",
        "tool_input": {"prompt": "go"},
    }

    assert rewrite(other) == {}
    assert rewrite(after) == {}


def test_a_request_the_mock_logged_whole_is_recorded_as_what_the_probe_compares(
    tmp_path: Path,
) -> None:
    log = tmp_path / "requests.jsonl"
    request: Json = {
        "system": "You are Claude Code.",
        "messages": [{"role": "user", "content": f"ran {REWRITE_TAG}"}],
        "tools": [{"name": "Bash", "description": "Runs", "input_schema": {}}],
    }
    _ = log.write_text(json.dumps(request) + "\n")

    assert requests_seen(log) == [
        {
            "speaker": "lead",
            "tools": ["Bash"],
            "witnesses": [REWRITE_TAG],
            "blocked": None,
        }
    ]


def changed(run: Logs) -> tuple[set[str], set[str]]:
    """The lines the diff against a healthy run removes and adds, unindented."""
    lines = diff(record(healthy_run()), record(run))[2:]
    removed = {line[1:].strip().rstrip(",") for line in lines if line.startswith("-")}
    added = {line[1:].strip().rstrip(",") for line in lines if line.startswith("+")}
    return removed, added


def updated(output: Json) -> Json:
    return as_dict(as_dict(output)["hookSpecificOutput"])["updatedInput"]


def as_dict(value: Json) -> Payload:
    assert isinstance(value, dict)
    return value


def as_list(value: Json) -> list[Json]:
    assert isinstance(value, list)
    return value


def started(tmp_path: Path, line_0: str | None) -> Json:
    """A SubagentStart as the probe records it, its agent's transcript
    holding `line_0`, or none at all."""
    main = tmp_path / "session.jsonl"
    if line_0 is not None:
        own = tmp_path / "session" / "subagents" / "agent-a1.jsonl"
        own.parent.mkdir(parents=True)
        _ = own.write_text(line_0)
    payload: Payload = {
        "hook_event_name": "SubagentStart",
        "agent_id": "a1",
        "agent_type": "probe",
        "cwd": str(REPO),
        "pwd": str(REPO),
        "transcript_path": str(main),
    }
    return event(cast("Payload", json.loads(with_line_0(json.dumps(payload)))), REPO)


def test_a_subagent_start_records_line_0_of_its_transcript(tmp_path: Path) -> None:
    line = {"type": "user", "message": {"role": "user", "content": "Run it."}}

    shown = started(tmp_path, json.dumps(line) + "\n{}\n")

    assert shown == {
        "event": "SubagentStart",
        "keys": ["agent_id", "agent_type", "cwd", "hook_event_name", "transcript_path"],
        "cwd": ".",
        "hook_runs_in_cwd": True,
        "agent_type": "probe",
        "line_0": {"type": "user", "content": "Run it."},
    }


@pytest.mark.parametrize(
    "line_0",
    [
        pytest.param(None, id="no transcript yet"),
        pytest.param('{"type": "user", "mess', id="line 0 still written"),
    ],
)
def test_a_subagent_start_with_no_whole_line_0_records_none(
    tmp_path: Path, line_0: str | None
) -> None:
    shown = started(tmp_path, line_0)

    assert isinstance(shown, dict)
    assert shown["line_0"] is None


def test_a_subagent_stop_records_what_its_last_assistant_message_says() -> None:
    stop: Payload = {
        "hook_event_name": "SubagentStop",
        "agent_type": "probe",
        "cwd": str(REPO),
        "pwd": str(REPO),
        "last_assistant_message": f"done {HANDBACK_TAG}",
    }

    assert event(stop, REPO) == {
        "event": "SubagentStop",
        "keys": ["agent_type", "cwd", "hook_event_name", "last_assistant_message"],
        "cwd": ".",
        "hook_runs_in_cwd": True,
        "agent_type": "probe",
        "last_assistant_message": f"done {HANDBACK_TAG}",
    }


def test_a_denied_call_records_the_classifiers_reason() -> None:
    denied: Payload = {
        "hook_event_name": "PermissionDenied",
        "cwd": str(REPO),
        "pwd": str(REPO),
        "tool_name": "Bash",
        "tool_input": {"command": BLOCKED_COMMAND},
        "reason": "[Some Rule] the classifier's words",
    }

    assert event(denied, REPO) == {
        "event": "PermissionDenied",
        "keys": ["cwd", "hook_event_name", "reason", "tool_input", "tool_name"],
        "cwd": ".",
        "hook_runs_in_cwd": True,
        "tool": "Bash",
        "input": {"command": BLOCKED_COMMAND},
        "reason": "[Some Rule] the classifier's words",
    }


def test_a_resume_under_the_same_agent_and_session_records_one_of_each() -> None:
    shown = resumed(resumed_run("a1", "s1"))

    assert (shown["agent_ids"], shown["sessions"]) == (1, ["session 1"])


def test_a_resume_under_a_new_agent_id_shows_in_the_record() -> None:
    assert resumed(resumed_run("a2", "s1"))["agent_ids"] == 2


def test_a_resume_under_a_new_session_shows_in_the_record() -> None:
    assert resumed(resumed_run("a1", "s2"))["sessions"] == ["session 1", "session 2"]


def test_the_resumed_agent_id_its_lead_sends_to_is_out_of_the_record() -> None:
    assert record(resumed_run("ab12", "s1", "ab12")) == record(
        resumed_run("cd34", "s1", "cd34")
    )


def test_the_second_handback_in_either_request_gives_the_same_record() -> None:
    after_the_wait = sublead_run([SPAWN_TAG], [HANDBACK_TAG], [], [HANDBACK_TAG])
    after_the_send = sublead_run([SPAWN_TAG], [HANDBACK_TAG], [HANDBACK_TAG], [])

    assert diff(record(after_the_wait), record(after_the_send)) == []


@pytest.mark.parametrize(
    "witnesses",
    [
        pytest.param(
            ([SPAWN_TAG], [HANDBACK_TAG], [], []), id="second hand-back missing"
        ),
        pytest.param(
            ([SPAWN_TAG], [HANDBACK_TAG], [HANDBACK_TAG], [HANDBACK_TAG]),
            id="second hand-back doubled",
        ),
        pytest.param(
            ([SPAWN_TAG], [], [HANDBACK_TAG], [HANDBACK_TAG]),
            id="first hand-back missing from the spawn's result",
        ),
    ],
)
def test_a_lost_or_doubled_handback_of_the_resumed_agent_fails_the_compare(
    witnesses: tuple[list[Json], ...],
) -> None:
    healthy = sublead_run([SPAWN_TAG], [HANDBACK_TAG], [], [HANDBACK_TAG])

    assert diff(record(healthy), record(sublead_run(*witnesses))) != []


def sublead_run(*witnesses: list[Json]) -> Logs:
    """The resume run whose subagent lead sends one request per argument,
    each holding those witnesses."""
    requests: list[Payload] = [
        {"speaker": "subagent lead", "tools": [], "witnesses": held}
        for held in witnesses
    ]
    return replace(resumed_run("a1", "s1"), requests=requests)


def resumed(run: Logs) -> Payload:
    return as_dict(as_dict(as_dict(record(run))["resume"])["probe-resumed"])


def resumed_run(again: str, session: str, first: str = "a1") -> Logs:
    """The lead in session s1 spawns a subagent lead, which sends to its
    subagent `first`; that subagent then starts again as `again` in
    `session`."""

    def start(agent: str, in_session: str) -> Payload:
        return {
            "hook_event_name": "SubagentStart",
            "session_id": in_session,
            "agent_id": agent,
            "agent_type": "probe-resumed",
            "cwd": str(REPO),
        }

    send: Payload = {
        "hook_event_name": "PreToolUse",
        "session_id": "s1",
        "agent_id": "lead-1",
        "agent_type": "probe-sublead",
        "cwd": str(REPO),
        "tool_name": "SendMessage",
        "tool_input": {"to": first, "message": "Resume the probe."},
    }
    lead: Payload = {"hook_event_name": "Stop", "session_id": "s1", "cwd": str(REPO)}
    hooks = [lead, start(first, "s1"), send, start(again, session)]
    return Logs(REPO, hooks, [], [], [])
