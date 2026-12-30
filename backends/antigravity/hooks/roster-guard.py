"""beforeTool hook on delegate: deny a subagent the caller's role may not start.

Usage: roster-guard.py <rosters.json>

The file is codegen/rosters.nix': role -> {"agents": [the roles it may start]},
with the key `lead` for the session's own agent. agy refuses such a spawn too, by
the agent file's `agents:`, but only after the hooks ran. This guard refuses it
before `state` records a subagent that never starts.

A role the file does not hold may start nobody. Any other fault is a bug, and
exits non-zero: the dispatcher tells the agent and lets the call go on to agy's
own check.
"""

import sys
from collections.abc import Mapping
from pathlib import Path

from agent_hook import (
    AfterTool,
    Agent,
    AgentError,
    AgentStart,
    AgentStop,
    BeforeTool,
    Caller,
    Deny,
    Json,
    PromptExpansion,
    Role,
    Root,
    SessionEnded,
    SessionStart,
    Spawned,
    Tool,
    ToolDenied,
    as_list,
    as_str,
    emit_result,
    parse_event,
    parse_json,
)
from agy_protocol import LEAD

type Rosters = Mapping[Role, frozenset[Role]]


def main() -> None:
    rosters = parse_rosters(parse_json(Path(sys.argv[1]).read_text()))
    match parse_event(sys.stdin.read()):
        case BeforeTool(tool=Tool.DELEGATE, caller=caller, input=tool_input):
            match refusal(rosters, roster_key(caller), tool_input.get("subagent_type")):
                case None:
                    pass
                case reason:
                    print(emit_result(Deny(reason)))
        case (
            BeforeTool()
            | SessionStart()
            | AfterTool()
            | AgentStart()
            | PromptExpansion()
            | AgentStop()
            | AgentError()
            | SessionEnded()
            | ToolDenied()
        ):
            pass


def parse_rosters(raw: Json) -> Rosters:
    match raw:
        case dict():
            return {Role(role): parse_roster(roster) for role, roster in raw.items()}
        case _:
            raise ValueError("rosters: not an object")


def parse_roster(raw: Json) -> frozenset[Role]:
    match raw:
        case {"agents": agents}:
            return frozenset(Role(as_str(agent)) for agent in as_list(agents))
        case _:
            raise ValueError("rosters: a role with no agents")


def roster_key(caller: Caller) -> Role | None:
    """None for a subagent whose role is unknown."""
    match caller:
        case Root(role=None):
            return LEAD
        case Root(role=role) | Spawned(agent=Agent(role=role)):
            return role


def refusal(rosters: Rosters, role: Role | None, child: Json) -> str | None:
    """Why `role` may not start `child`; None when it may."""
    allowed = (
        frozenset[Role]() if role is None else rosters.get(role, frozenset[Role]())
    )
    match child:
        case str() if child in allowed:
            return None
        case _:
            pass
    who = "an unknown role" if role is None else f"the role {role}"
    names = ", ".join(sorted(allowed)) or "nobody"
    return f"Blocked: {who} may not start the subagent {child}. It may start: {names}."


if __name__ == "__main__":
    main()
