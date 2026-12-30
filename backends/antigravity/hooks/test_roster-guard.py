"""The roster guard's program, on a made-up rosters.json."""

import json
import os
import subprocess
from pathlib import Path

import agent_hook
import pytest
from agent_hook import (
    Agent,
    AgentId,
    Allow,
    BeforeTool,
    Caller,
    Deny,
    Harness,
    JsonObject,
    Role,
    Root,
    SessionId,
    Spawned,
    Tool,
    Verdict,
    emit_event,
    parse_verdict,
)
from hypothesis import given, settings
from json_strategies import json_objects

GUARD = Path(__file__).with_name("roster-guard.py")
ROSTERS: JsonObject = {
    "lead": {"agents": ["engineer", "reviewer"]},
    "engineer": {"agents": ["reviewer"]},
    "reviewer": {"agents": []},
}


def subagent(role: str | None) -> Spawned:
    return Spawned(Agent(AgentId("c1"), None if role is None else Role(role)))


@pytest.mark.parametrize(
    ("caller", "child"),
    [
        pytest.param(Root(None), "engineer", id="the lead"),
        pytest.param(Root(Role("engineer")), "reviewer", id="a lead with a role"),
        pytest.param(subagent("engineer"), "reviewer", id="a subagent"),
    ],
)
def test_a_role_starts_a_subagent_of_its_roster(
    caller: Caller, child: str, tmp_path: Path
) -> None:
    assert judge(tmp_path, spawn(caller, {"subagent_type": child})) == Allow()


@pytest.mark.parametrize(
    ("caller", "child"),
    [
        pytest.param(Root(None), "stranger", id="the lead, no such role"),
        pytest.param(Root(Role("engineer")), "engineer", id="a lead with a role"),
        pytest.param(subagent("engineer"), "engineer", id="a subagent"),
        pytest.param(subagent("reviewer"), "reviewer", id="an empty roster"),
        pytest.param(subagent("stranger"), "reviewer", id="a role with no roster"),
        pytest.param(subagent(None), "reviewer", id="a subagent of unknown role"),
    ],
)
def test_a_role_starts_nobody_else(caller: Caller, child: str, tmp_path: Path) -> None:
    verdict = judge(tmp_path, spawn(caller, {"subagent_type": child}))

    assert isinstance(verdict, Deny)


def test_a_deny_names_whom_the_role_may_start(tmp_path: Path) -> None:
    verdict = judge(tmp_path, spawn(Root(None), {"subagent_type": "qa"}))

    assert verdict == Deny(
        """Blocked: the role lead may not start the subagent qa. \
It may start: engineer, reviewer."""
    )


def test_a_call_that_starts_no_subagent_is_allowed(tmp_path: Path) -> None:
    event = before(subagent("reviewer"), Tool.SHELL, {"command": "ls"})

    assert judge(tmp_path, event) == Allow()


# Few examples: each starts a program.
@settings(max_examples=25, deadline=None)
@given(tool_input=json_objects)
def test_a_spawn_that_names_no_subagent_of_the_roster_is_denied(
    tool_input: JsonObject, tmp_path_factory: pytest.TempPathFactory
) -> None:
    unnamed = {k: v for k, v in tool_input.items() if k != "subagent_type"}
    odd: JsonObject = {**unnamed, "subagent_type": tool_input}

    for given_input in (unnamed, odd):
        verdict = judge(
            tmp_path_factory.mktemp("rosters"), spawn(Root(None), given_input)
        )
        assert isinstance(verdict, Deny)


def spawn(caller: Caller, tool_input: JsonObject) -> BeforeTool:
    return before(caller, Tool.DELEGATE, tool_input)


def before(caller: Caller, tool: Tool, tool_input: JsonObject) -> BeforeTool:
    return BeforeTool(
        SessionId("s1"),
        Path("/"),
        caller,
        tool,
        tool_input,
        harness=Harness("antigravity"),
    )


def judge(folder: Path, event: BeforeTool) -> Verdict:
    rosters = folder / "rosters.json"
    _ = rosters.write_text(json.dumps(ROSTERS))
    done = subprocess.run(
        [os.environ["STDLIB_PYTHON"], str(GUARD), str(rosters)],
        input=emit_event(event),
        env={"PYTHONPATH": str(Path(agent_hook.__file__).parent)},
        capture_output=True,
        text=True,
        check=True,
    )
    return parse_verdict(done.stdout)
