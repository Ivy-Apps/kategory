"""The hooks end to end, as each flavor deploys them: Claude's hook JSON, shaped
as the contract snapshot or the live probe recorded it, through the hook
commands its settings.json holds, against a transcript on disk: the guards, and
the state hooks that bind an agent to its run, deny a `state` call at another
run, tell how work begins, log each blocked call and save the person's words."""

import json
import os
import re
import sqlite3
import subprocess
from collections.abc import Callable
from pathlib import Path
from typing import cast

import pytest
from agent_hook import JsonObject
from recorded_events import recorded
from transcript_fixtures import bash, human, model_call, prompt, write_transcript

# Flavor name -> its settings.json, as installed.
SETTINGS = cast("dict[str, str]", json.loads(os.environ["CLAUDE_SETTINGS"]))
CONTRACT = Path(__file__).parents[1] / "contract"
SNAPSHOT = cast("JsonObject", json.loads((CONTRACT / "snapshot.json").read_text()))

# The synthetic secret file every test build gives the base profile.
QA_KEY_FILE = "/run/secrets/qa-sepolia-key"
WORKER = "a1b2"
REFACTORER = "c3d4"
# Before, and after, every start the real `state` stamps with its clock.
LONG_AGO = "2020-01-01T00:00:00.000Z"
LATER = "2100-01-01T00:00:00.000Z"

flavors = pytest.mark.parametrize("flavor", sorted(SETTINGS))


@pytest.fixture(autouse=True)
def own_state_home(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    """Each test's hooks keep their agents' bindings to runs apart."""
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path / "state-home"))


@flavors
def test_a_long_foreground_sleep_is_denied_with_the_wait_hint(
    flavor: str, tmp_path: Path
) -> None:
    told = denied(flavor, shell_call(tmp_path, "sleep 60"))

    assert "run_in_background" in told


@flavors
def test_a_large_cat_is_denied_with_the_read_hint(flavor: str, tmp_path: Path) -> None:
    _ = (tmp_path / "huge").write_bytes(bytes(26_000))

    told = denied(flavor, shell_call(tmp_path, "cat huge"))

    assert "rg -n first" in told


@flavors
def test_a_call_two_guards_deny_tells_both_hints(flavor: str, tmp_path: Path) -> None:
    _ = (tmp_path / "huge").write_bytes(bytes(26_000))

    told = denied(flavor, shell_call(tmp_path, "cat huge; sleep 60"))

    assert "rg -n first" in told
    assert "run_in_background" in told


@flavors
def test_a_secret_path_is_denied(flavor: str, tmp_path: Path) -> None:
    told = denied(flavor, shell_call(tmp_path, f"cat {QA_KEY_FILE}"))

    assert "Never read it from a shell" in told


@flavors
def test_a_subagents_ci_watch_is_denied(flavor: str, tmp_path: Path) -> None:
    told = denied(flavor, shell_call(tmp_path, "gh pr checks 7 --watch", agent=WORKER))

    assert "never waits on CI" in told


@flavors
def test_a_subagents_one_shot_ci_read_after_an_earlier_one_is_allowed(
    flavor: str, tmp_path: Path
) -> None:
    write_transcript(
        worker_transcript(tmp_path),
        model_call("m1", 1_000, bash("toolu_m1", "gh pr checks 7")),
    )

    payload = shell_call(tmp_path, "gh pr checks 7", agent=WORKER)

    assert answer(flavor, "PreToolUse", payload) == {}


@flavors
def test_the_leads_second_ci_read_is_allowed(flavor: str, tmp_path: Path) -> None:
    write_transcript(
        lead_transcript(tmp_path),
        model_call("m1", 1_000, bash("toolu_m1", "gh pr checks 7")),
    )

    assert answer(flavor, "PreToolUse", shell_call(tmp_path, "gh pr checks 7")) == {}


@flavors
def test_a_subagents_background_spawn_is_denied(flavor: str, tmp_path: Path) -> None:
    told = denied(flavor, spawn_call(tmp_path, background=True, agent=WORKER))

    assert "re-call with run_in_background: false" in told


@flavors
def test_a_subagents_spawn_with_no_background_key_is_denied(
    flavor: str, tmp_path: Path
) -> None:
    told = denied(flavor, spawn_call(tmp_path, background=None, agent=WORKER))

    assert "re-call with run_in_background: false" in told


@flavors
def test_a_subagents_foreground_spawn_is_allowed(flavor: str, tmp_path: Path) -> None:
    payload = spawn_call(tmp_path, background=False, agent=WORKER)

    assert "hookSpecificOutput" not in answer(flavor, "PreToolUse", payload)


@flavors
def test_the_leads_background_spawn_is_allowed(flavor: str, tmp_path: Path) -> None:
    payload = spawn_call(tmp_path, background=True)

    assert "hookSpecificOutput" not in answer(flavor, "PreToolUse", payload)


@flavors
def test_crossing_300k_after_an_mcp_tool_gives_the_notice(
    flavor: str, tmp_path: Path
) -> None:
    write_transcript(
        lead_transcript(tmp_path),
        [
            *model_call("m1", 298_000, bash("toolu_m1", "ls")),
            *model_call("m2", 300_500, bash("toolu_m2", "ls")),
        ],
    )

    output = answer(flavor, "PostToolUse", mcp_result(tmp_path))

    assert "Context 300k" in additional_context(output)


@flavors
def test_a_subagent_claude_names_no_id_still_runs_the_guards(
    flavor: str, tmp_path: Path
) -> None:
    no_id = shell_call(tmp_path, f"cat {QA_KEY_FILE}", agent=WORKER) | {
        "agent_id": None
    }

    assert "Never read it from a shell" in denied(flavor, no_id)


@flavors
def test_a_state_call_at_another_run_than_the_agents_is_denied_with_the_fix(
    flavor: str, tmp_path: Path
) -> None:
    own, foreign = bound_engineer(flavor, tmp_path)

    told = denied(
        flavor, shell_call(foreign, "state next", agent=WORKER, role="engineer")
    )

    assert f"fix: cd {own} && state next" in told


@flavors
def test_a_state_call_in_the_agents_own_worktree_is_allowed(
    flavor: str, tmp_path: Path
) -> None:
    own, foreign = bound_engineer(flavor, tmp_path)

    payload = shell_call(
        foreign, f"cd {own} && state next", agent=WORKER, role="engineer"
    )

    assert answer(flavor, "PreToolUse", payload) == {}


@flavors
def test_a_spawned_engineer_is_told_its_run_starts_at_its_state_init_line(
    flavor: str, tmp_path: Path
) -> None:
    started = recorded("SubagentStart") | {
        "cwd": str(tmp_path),
        "agent_type": "engineer",
    }

    told = additional_context(answer(flavor, "SubagentStart", started))

    assert "the `state init` line" in told


@flavors
def test_a_spawned_worker_with_no_run_in_its_cwd_is_told_nothing(
    flavor: str, tmp_path: Path
) -> None:
    started = recorded("SubagentStart") | {
        "cwd": str(tmp_path),
        "agent_type": "implementer",
    }

    assert answer(flavor, "SubagentStart", started) == {}


@flavors
def test_a_spawned_worker_at_a_run_with_no_open_job_is_told_nothing(
    flavor: str, tmp_path: Path
) -> None:
    own = worktree(tmp_path / "own")
    _ = state_run(own, f"state init --notes {tmp_path}/notes/")
    started = recorded("SubagentStart") | {
        "cwd": str(own),
        "agent_type": "implementer",
    }

    assert answer(flavor, "SubagentStart", started) == {}


@flavors
def test_a_spawned_agent_of_no_state_role_is_told_nothing(
    flavor: str, tmp_path: Path
) -> None:
    started = recorded("SubagentStart") | {"cwd": str(tmp_path)}

    assert answer(flavor, "SubagentStart", started) == {}


@flavors
def test_a_typed_engineer_skill_is_told_it_begins_with_state(
    flavor: str, tmp_path: Path
) -> None:
    typed = recorded("UserPromptExpansion") | {
        "cwd": str(tmp_path),
        "command_name": "engineer",
        "prompt": "/engineer fix it",
    }

    told = additional_context(answer(flavor, "UserPromptExpansion", typed))

    assert "`state init ...`" in told


@flavors
def test_a_called_engineer_skill_is_told_it_begins_with_state(
    flavor: str, tmp_path: Path
) -> None:
    skill: JsonObject = {
        "tool_name": "Skill",
        "tool_input": {"skill": "10x-engineer", "args": "fix it"},
    }

    told = additional_context(
        answer(flavor, "PreToolUse", shell_call(tmp_path, "") | skill)
    )

    assert "`state init ...`" in told


@flavors
def test_a_call_a_guard_denies_is_one_logged_denial_with_its_whole_command(
    flavor: str, tmp_path: Path
) -> None:
    _, foreign = bound_engineer(flavor, tmp_path)
    command = f"sleep 60; echo {'x' * 5_000}"

    told = denied(flavor, shell_call(foreign, command, agent=WORKER, role="engineer"))

    assert "run_in_background" in told
    assert blocks_logged(tmp_path) == [
        (
            "tool_denied",
            {
                "agent": WORKER,
                "tool_call_id": "toolu_now",
                "denied": {"kind": "shell", "command": command},
                "denier": {"kind": "guard", "hook": "wait-guard"},
                "denial_reason": told,
            },
        )
    ]


@flavors
def test_a_call_auto_mode_blocks_is_one_logged_denial_with_its_rule(
    flavor: str, tmp_path: Path
) -> None:
    _, foreign = bound_engineer(flavor, tmp_path)
    reason = "[Destructive or Unwanted Actions] It deploys unreviewed code."
    blocked: JsonObject = {"hook_event_name": "PermissionDenied", "reason": reason}
    call = shell_call(foreign, "make deploy", agent=WORKER, role="engineer")

    said = answer(flavor, "PermissionDenied", snapshot_shaped(call | blocked))

    assert said == {}
    assert blocks_logged(tmp_path) == [
        (
            "tool_denied",
            {
                "agent": WORKER,
                "tool_call_id": "toolu_now",
                "denied": {"kind": "shell", "command": "make deploy"},
                "denier": {
                    "kind": "reviewer",
                    "verdict": "denied",
                    "rule": "Destructive or Unwanted Actions",
                },
                "denial_reason": reason,
            },
        )
    ]


# The kernel's own hooks log what they refuse, so `state-hook denied` skips
# their denials by the hooks' names. These three hold the names that
# Processes.Hooks.Logic.Denied matches to the installed manifest's.


@flavors
def test_a_refused_hand_back_is_logged_as_that_alone(
    flavor: str, tmp_path: Path
) -> None:
    own, _ = bound_engineer(flavor, tmp_path)
    _ = state_run(own, "state override refactor tested")
    task = "Refactor the diff."
    _ = answer(flavor, "PreToolUse", engineers_spawn(own, "refactorer", task))
    write_transcript(
        subagent_transcript(own, REFACTORER), [prompt("2026-12-28T10:00:00.000Z", task)]
    )
    handback: JsonObject = {
        "tool_name": "SubagentHandback",
        "tool_input": {"message": "Done, all green."},
    }

    _ = denied(
        flavor, shell_call(own, "", agent=REFACTORER, role="refactorer") | handback
    )

    assert [event for event, _ in blocks_logged(tmp_path)] == ["handback_refused"]


@flavors
def test_a_spawn_the_spawn_hook_refuses_is_logged_as_that_alone(
    flavor: str, tmp_path: Path
) -> None:
    own, _ = bound_engineer(flavor, tmp_path)

    _ = denied(
        flavor, engineers_spawn(own, "verifier", "Verifier: 1\nCheck the finding.\n")
    )

    assert [event for event, _ in blocks_logged(tmp_path)] == ["spawn_refused"]


@flavors
def test_a_spawn_held_at_the_leads_context_limit_is_logged_as_that_alone(
    flavor: str, tmp_path: Path
) -> None:
    own, _ = bound_engineer(flavor, tmp_path)
    write_transcript(
        worker_transcript(own),
        [
            *model_call("m1", 250_000, bash("toolu_m1", "ls")),
            *model_call("m2", 270_000, bash("toolu_m2", "ls")),
        ],
    )
    crossing = shell_ran(own, "ls", "", agent=WORKER, role="engineer")
    _ = answer(flavor, "PostToolUse", crossing)

    _ = denied(flavor, engineers_spawn(own, "implementer", "Build it."))

    assert [event for event, _ in blocks_logged(tmp_path)] == ["spawn_refused"]


# ---- Claude's side ------------------------------------------------------------------


@flavors
def test_the_persons_words_are_saved_once_and_only_new_ones_start_state(
    flavor: str, tmp_path: Path
) -> None:
    lead = worktree(tmp_path / "lead")
    run = led_run(flavor, lead, tmp_path / "notes")
    call = shell_call(lead, "ls")
    hooks, starts = counting_starts(flavor, call, tmp_path)
    one, two = human("m1", LATER, "Keep it simple."), human("m2", LATER, "And small.")

    write_transcript(lead_transcript(lead), [one])
    _ = reply(hooks, call)
    _ = reply(hooks, call)
    once = (words_saved(tmp_path), starts())
    write_transcript(lead_transcript(lead), [one, two])
    _ = reply(hooks, call)

    assert once == ([(run, "Keep it simple.")], 1)
    assert words_saved(tmp_path) == [(run, "Keep it simple."), (run, "And small.")]
    assert starts() == 2


@flavors
def test_words_a_sessions_first_run_saved_reach_the_run_it_starts_next(
    flavor: str, tmp_path: Path
) -> None:
    lead, second = worktree(tmp_path / "lead"), worktree(tmp_path / "second")
    write_transcript(lead_transcript(lead), [human("m1", LONG_AGO, "Build A, then B.")])
    run_a = led_run(flavor, lead, tmp_path / "notes-a")
    _ = answer(flavor, "PreToolUse", shell_call(lead, "ls"))

    run_b = led_run(flavor, lead, tmp_path / "notes-b", at=second)
    _ = answer(flavor, "PreToolUse", shell_call(lead, "ls"))

    assert words_saved(tmp_path) == [
        (run_a, "Build A, then B."),
        (run_b, "Build A, then B."),
    ]


@flavors
@pytest.mark.parametrize("event", ["Stop", "SessionEnd"])
def test_words_typed_after_the_last_tool_are_saved_at_the_end(
    flavor: str, event: str, tmp_path: Path
) -> None:
    lead = worktree(tmp_path / "lead")
    run = led_run(flavor, lead, tmp_path / "notes")
    write_transcript(lead_transcript(lead), [human("m1", LATER, "One more thing.")])
    end = recorded(event) | {
        "session_id": "abc123",
        "transcript_path": str(lead_transcript(lead)),
        "cwd": str(lead),
    }

    _ = answer(flavor, event, end)

    assert words_saved(tmp_path) == [(run, "One more thing.")]


def answer(flavor: str, event: str, payload: JsonObject) -> JsonObject:
    """What Claude reads back from the flavor's hooks for `payload`."""
    return reply(hook_command(flavor, event, payload), payload)


def hook_command(flavor: str, event: str, payload: JsonObject) -> list[str]:
    """The one command that runs the vendor-free hooks: a Stop also starts
    `claude-wake`, which is none of them."""
    commands = [
        command.split(" ")
        for command in hook_commands(flavor, event, matched_on(payload))
        if "/agent-hook-claude " in command
    ]
    assert len(commands) == 1, commands
    return commands[0]


def reply(command: list[str], payload: JsonObject) -> JsonObject:
    """What the hook command prints for `payload`, run in its `cwd` as Claude
    runs it (the snapshot's `hook_runs_in_cwd`)."""
    done = subprocess.run(
        command,
        cwd=cast("str", payload["cwd"]),
        input=json.dumps(payload),
        capture_output=True,
        text=True,
        check=False,
    )
    assert (done.returncode, done.stderr) == (0, ""), done.stderr
    return cast("JsonObject", json.loads(done.stdout))


def matched_on(payload: JsonObject) -> str:
    """What an event's matcher reads (Claude's hooks docs): a tool call's tool,
    a subagent start's type, a typed skill's name."""
    match payload["hook_event_name"]:
        case "SubagentStart":
            return cast("str", payload["agent_type"])
        case "UserPromptExpansion":
            return cast("str", payload["command_name"])
        case "Stop" | "SessionEnd":
            return ""
        case _:
            return cast("str", payload["tool_name"])


def hook_commands(flavor: str, event: str, tool: str) -> list[str]:
    """The commands Claude runs for an event matched on `tool`: those whose
    matcher, a regular expression, matches it, or that have none."""
    settings = cast("JsonObject", json.loads(Path(SETTINGS[flavor]).read_text()))
    entries = cast("dict[str, list[JsonObject]]", settings["hooks"])[event]
    return [
        cast("str", hook["command"])
        for entry in entries
        if re.fullmatch(cast("str", entry.get("matcher") or ".*"), tool)
        for hook in cast("list[JsonObject]", entry["hooks"])
    ]


def denied(flavor: str, payload: JsonObject) -> str:
    output = answer(flavor, "PreToolUse", payload)
    specific = cast("JsonObject", output["hookSpecificOutput"])
    assert specific["permissionDecision"] == "deny"
    return cast("str", specific["permissionDecisionReason"])


def additional_context(output: JsonObject) -> str:
    specific = cast("JsonObject", output["hookSpecificOutput"])
    return cast("str", specific["additionalContext"])


def shell_call(
    root: Path, command: str, agent: str | None = None, role: str = "implementer"
) -> JsonObject:
    """A PreToolUse payload of a Bash call, with the keys the snapshot holds."""
    payload: JsonObject = {
        "session_id": "abc123",
        "transcript_path": str(lead_transcript(root)),
        "cwd": str(root),
        "permission_mode": "auto",
        "effort": "high",
        "prompt_id": "p1",
        # Since 2.1.348. The guards read neither, so their values are a guess.
        "model": "claude-opus-5-5",
        "context_window": {"context_window_size": 200000, "total_input_tokens": 1},
        "hook_event_name": "PreToolUse",
        "tool_name": "Bash",
        "tool_input": {"command": command, "description": "run it"},
        "tool_use_id": "toolu_now",
    }
    if agent is not None:
        payload |= {"agent_id": agent, "agent_type": role}
    return snapshot_shaped(payload)


def spawn_call(
    root: Path, *, background: bool | None, agent: str | None = None
) -> JsonObject:
    """A PreToolUse payload of an Agent call, by the lead unless `agent`. A
    `background` of None omits the key."""
    flag: JsonObject = {} if background is None else {"run_in_background": background}
    spawn: JsonObject = {
        "tool_name": "Agent",
        "tool_input": {
            "description": "d",
            "prompt": "p",
            "subagent_type": "implementer",
        }
        | flag,
    }
    return snapshot_shaped(shell_call(root, "", agent) | spawn)


def engineers_spawn(root: Path, role: str, task: str) -> JsonObject:
    """`bound_engineer`'s own spawn of a subagent of this role and prompt."""
    spawn: JsonObject = {
        "agent_type": "engineer",
        "tool_input": {
            "description": "d",
            "prompt": task,
            "subagent_type": role,
            "run_in_background": False,
        },
    }
    return spawn_call(root, background=False, agent=WORKER) | spawn


def shell_ran(
    root: Path, command: str, stdout: str, agent: str | None, role: str
) -> JsonObject:
    """The PostToolUse payload of that Bash call, once it printed `stdout`."""
    ran: JsonObject = {
        "hook_event_name": "PostToolUse",
        "tool_response": {"stdout": stdout, "stderr": "", "interrupted": False},
        "duration_ms": 120,
    }
    return snapshot_shaped(shell_call(root, command, agent, role) | ran)


def bound_engineer(flavor: str, tmp_path: Path) -> tuple[Path, Path]:
    """An engineer whose hooks fire in a foreign worktree, bound by its `state
    init` to its own: the two worktrees, its own first. The run is real, in
    the test's run store, which alone places it at its worktree."""
    own, foreign = worktree(tmp_path / "own"), worktree(tmp_path / "foreign")
    command = f"state init --notes {tmp_path}/notes/"
    ran_init = shell_ran(
        foreign,
        f"cd {own} && {command}",
        state_run(own, command),
        agent=WORKER,
        role="engineer",
    )
    _ = answer(flavor, "PostToolUse", ran_init)
    return own, foreign


def led_run(flavor: str, lead: Path, notes: Path, at: Path | None = None) -> str:
    """The id of a real run the lead's `state init` started `at` a worktree,
    its own unless given, and its session is bound to."""
    command = f"state init --notes {notes}/"
    printed = state_run(at or lead, command)
    ran = shell_ran(lead, command, printed, agent=None, role="")
    _ = answer(flavor, "PostToolUse", ran)
    return printed.split()[1]


def counting_starts(
    flavor: str, call: JsonObject, tmp_path: Path
) -> tuple[list[str], Callable[[], int]]:
    """The flavor's hook command for `call`, and how often it has started
    `state` to save the person's words."""
    started, counter = tmp_path / "started", tmp_path / "counted"
    _ = counter.write_text(f'#!/bin/sh\necho >>"{started}"\nexec "$@"\n')
    counter.chmod(0o755)
    *adapter, shipped = hook_command(flavor, "PreToolUse", call)
    manifest = cast(
        "dict[str, list[JsonObject]]", json.loads(Path(shipped).read_text())
    )
    for hook in manifest["beforeTool"]:
        if hook["name"] == "state-messages":
            hook["command"] = [str(counter), *cast("list[str]", hook["command"])]
    counted = tmp_path / "manifest.json"
    _ = counted.write_text(json.dumps(manifest))
    return [*adapter, str(counted)], lambda: len(started.read_text().splitlines())


def mcp_result(root: Path) -> JsonObject:
    """A PostToolUse payload of the lead's MCP call."""
    result: JsonObject = {
        "hook_event_name": "PostToolUse",
        "tool_name": "mcp__github__get_pull_request",
        "tool_input": {"pullNumber": 7},
        "tool_response": [{"type": "text", "text": "{}"}],
        "duration_ms": 120,
    }
    return snapshot_shaped(shell_call(root, "") | result)


def snapshot_shaped(payload: JsonObject) -> JsonObject:
    """`payload`, once its keys are those the snapshot recorded for its event
    and speaker: a payload Claude does not send would prove nothing."""
    recorded = [
        set(cast("list[str]", event["keys"]))
        for event in cast("list[JsonObject]", SNAPSHOT["events"])
        if event["event"] == payload["hook_event_name"]
    ]
    assert set(payload) in recorded, sorted(payload)
    return payload


def worktree(path: Path) -> Path:
    """A fresh git worktree at `path`, with a commit, as git names its top."""
    _ = subprocess.run(["git", "init", "-q", str(path)], check=True)
    commit = ["commit", "-q", "--allow-empty", "-m", "base"]
    _ = subprocess.run(
        ["git", "-c", "user.name=t", "-c", "user.email=t@t", *commit],
        cwd=path,
        check=True,
    )
    return path.resolve()


def state_run(cwd: Path, command: str) -> str:
    """What the real `state` printed for `command`, run in `cwd` against the
    test's run store."""
    done = subprocess.run(
        [os.environ["STATE"], *command.split(" ")[1:]],
        cwd=cwd,
        capture_output=True,
        text=True,
        check=False,
    )
    assert done.returncode == 0, done.stderr
    return done.stdout


def blocks_logged(tmp_path: Path) -> list[tuple[str, JsonObject]]:
    """Each refusal and denial the test's run store holds, its type and data."""
    blocks = ("tool_denied", "spawn_refused", "handback_refused")
    return [(event, data) for _, event, data in logged(tmp_path) if event in blocks]


def words_saved(tmp_path: Path) -> list[tuple[str, str]]:
    """Each message of the person the test's run store holds, after its run."""
    return [
        (run, cast("str", data["text"]))
        for run, event, data in logged(tmp_path)
        if event == "user_message"
    ]


def logged(tmp_path: Path) -> list[tuple[str, str, JsonObject]]:
    """Each event the test's run store holds, its run, type and data, oldest
    first: read from the table, as a recorder's failure is silent."""
    store = tmp_path / "state-home" / "state" / "kernel-v2.db"
    with sqlite3.connect(store) as connection:
        rows = cast(
            "list[tuple[str, str, str]]",
            connection.execute(
                "SELECT run_id, type, data FROM events ORDER BY position"
            ).fetchall(),
        )
    return [
        (run, event, cast("JsonObject", json.loads(data))) for run, event, data in rows
    ]


# ---- The transcript, in Claude's layout ---------------------------------------------


def lead_transcript(root: Path) -> Path:
    return root / "abc123.jsonl"


def worker_transcript(root: Path) -> Path:
    return subagent_transcript(root, WORKER)


def subagent_transcript(root: Path, agent: str) -> Path:
    return root / "abc123" / "subagents" / f"agent-{agent}.jsonl"
