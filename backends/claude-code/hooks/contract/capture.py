"""What every role, lead and skill receives from the real Claude Code.

    capture.py <config.json> <out>   writes <out>/<flavor>/<name>.json

Runs each flavor's shipped wrapper against model.py: one plain lead that spawns
every role, one session per role that leads a flow (`--agent <role>`) and one
per skill (`/<skill> <brief>`). A capture is the first request a name
sent, raw: some values in it vary by run, day and machine. default.nix derives
the names from what is installed; one with no request, or with several, fails
the run.
"""

import json
import os
import shutil
import subprocess
import sys
from collections.abc import Iterable
from dataclasses import dataclass
from functools import partial
from pathlib import Path
from typing import TypedDict, cast

from client import AUTO_MODE_RUN, PINNED_CLOCK, claude, offline_env, read_jsonl
from model import (
    ALLOW,
    Json,
    Payload,
    Speaker,
    Text,
    Turn,
    messages,
    serve,
    spawn,
    speaker,
    turns_taken,
)

# The lead that spawns every role takes about a minute, two on a busy machine.
TIMEOUT_SECONDS = 900
# UTC spelled out: a date with no offset is read in the local zone.
COMMIT_DATE = "2026-01-01T00:00:00Z"

# The kernel's hook lines, as Claude Code shows them to the model.
LEAD_ROLE_START = (
    "SubagentStart hook additional context: state: this lead's run is driven by"
    " `state`. Its first command is the `state init` line in its prompt, as"
    " written; then `state next`, until it prints DONE."
)
SKILL_START = (
    "UserPromptExpansion hook additional context: state: this skill begins with"
    " `state`: `state init ...`, then `state next`."
)
# The role whose start the kernel answers with LEAD_ROLE_START.
STATE_LED_ROLE = "engineer"
# Claude Code appends `ARGUMENTS: <args>` to a typed skill's text only when no
# `$` placeholder in it takes an argument. These have one.
SKILLS_WITH_PLACEHOLDER = ("10x-engineer", "architect", "engineer", "qa")


@dataclass(frozen=True, slots=True)
class Role:
    """A role the plain lead spawns."""

    name: str


@dataclass(frozen=True, slots=True)
class PlainLead:
    """The session of a person who typed no skill."""


@dataclass(frozen=True, slots=True)
class Lead:
    """A session started as a role that leads a flow."""

    role: str


@dataclass(frozen=True, slots=True)
class FlowSkill:
    """A session whose person typed a skill that leads a flow: the kernel
    answers it with SKILL_START."""

    name: str


@dataclass(frozen=True, slots=True)
class Skill:
    """A session whose person typed any other skill."""

    name: str


type Session = PlainLead | Lead | FlowSkill | Skill
type Name = Role | Session


class Flavor(TypedDict):
    """A shipped wrapper, what its host links under the home before it runs
    (home path -> store path), and the names it installs."""

    program: str
    links: dict[str, str]
    roles: list[str]
    leads: list[str]
    flowSkills: list[str]
    skills: list[str]


class CaptureError(Exception):
    pass


def main(argv: list[str]) -> int:
    match argv:
        case [config_file, out]:
            text = Path(config_file).read_text()
            flavors = cast("dict[str, Flavor]", json.loads(text))
        case _:
            print(__doc__, file=sys.stderr)
            return 2
    for flavor_name, flavor in flavors.items():
        log = Path.cwd() / f"{flavor_name}.jsonl"
        requests = run(Path.cwd(), log, flavor)
        for name in (*roles_of(flavor), *sessions_of(flavor)):
            file = Path(out) / flavor_name / f"{label(name)}.json"
            file.parent.mkdir(parents=True, exist_ok=True)
            shown = capture(flavor_name, name, first_request(requests, name))
            _ = file.write_text(json.dumps(shown, indent=2) + "\n")
    return 0


def run(work: Path, log: Path, flavor: Flavor) -> list[Payload]:
    """Every request the flavor's sessions sent. All sessions of all flavors
    share one home and one project path, so neither's name reaches a text."""
    home, project = work / "home", work / "project"
    make_repo(project)
    server = serve(log, partial(answer, roles_of(flavor)))
    env = {
        **offline_env(server.server_port, home),
        # Outside the home, which is emptied while claude-kategory's detached
        # listener still writes its store.
        "XDG_STATE_HOME": str(work / "state"),
        "KATEGORY_WAKE": "off",
    }
    try:
        for session in sessions_of(flavor):
            make_home(home, flavor["links"])
            argv = [
                *PINNED_CLOCK,
                flavor["program"],
                *AUTO_MODE_RUN,
                *arguments(session),
            ]
            _ = claude(argv, project, env, TIMEOUT_SECONDS)
    finally:
        server.shutdown()
    return read_jsonl(log)


def roles_of(flavor: Flavor) -> list[Role]:
    return [Role(role) for role in flavor["roles"]]


def sessions_of(flavor: Flavor) -> list[Session]:
    return [
        PlainLead(),
        *(Lead(role) for role in flavor["leads"]),
        *(FlowSkill(skill) for skill in flavor["flowSkills"]),
        *(Skill(skill) for skill in flavor["skills"]),
    ]


def make_repo(project: Path) -> None:
    """The project every session opens: one commit, the same hash every run."""
    make_empty(project)
    _ = (project / "README.md").write_text("A fixture.\n")
    env = {
        "PATH": os.environ["PATH"],
        "GIT_AUTHOR_DATE": COMMIT_DATE,
        "GIT_COMMITTER_DATE": COMMIT_DATE,
    }
    for command in (
        ["init", "--quiet", "--initial-branch", "main"],
        ["config", "user.name", "fixture"],
        ["config", "user.email", "fixture@example.invalid"],
        ["add", "README.md"],
        ["commit", "--quiet", "--message", "first commit"],
    ):
        _ = subprocess.run(["git", *command], cwd=project, env=env, check=True)


def make_home(home: Path, links: dict[str, str]) -> None:
    make_empty(home)
    for path, target in links.items():
        link = home / path
        link.parent.mkdir(parents=True, exist_ok=True)
        link.symlink_to(target)


def make_empty(directory: Path) -> None:
    if directory.exists():
        shutil.rmtree(directory)
    directory.mkdir()


def arguments(session: Session) -> list[str]:
    match session:
        case PlainLead():
            return ["--", brief(session)]
        case Lead(role):
            return ["--agent", role, "--", brief(session)]
        case FlowSkill(name) | Skill(name):
            return ["--", f"/{name} {brief(session)}"]


def answer(roles: list[Role], request: Payload) -> Turn:
    """The plain lead spawns one role per turn; everyone else ends at once."""
    spawned = turns_taken(request)
    match request:
        case _ if speaker(request) is Speaker.CLASSIFIER:
            return ALLOW
        case _ if holds(request, brief(PlainLead())) and spawned < len(roles):
            role = roles[spawned]
            return spawn(role.name, "Capture the role", brief(role))
        case _:
            return Text("done")


def first_request(requests: Iterable[Payload], name: Name) -> Payload:
    """The request that opened the name's conversation, found by its brief:
    requests arrive in no fixed order."""
    found = [
        request
        for request in requests
        if request.get("tools")
        and turns_taken(request) == 0
        and holds(request, brief(name))
    ]
    match found:
        case [request]:
            return request
        case _:
            raise CaptureError(f"{label(name)}: {len(found)} first requests, not one")


def holds(request: Payload, wanted: str) -> bool:
    """Whether a user block is the brief, or a typed skill's arguments are.
    Never a substring: a child's request quotes its lead's prompt."""
    return any(
        text.strip() == wanted or f"<command-args>{wanted}</command-args>" in text
        for message in messages(request)
        if message.get("role") == "user"
        for text in texts(message.get("content"))
    )


def capture(flavor: str, name: Name, request: Payload) -> Payload:
    return {
        "flavor": flavor,
        "name": label(name),
        "system": [*texts(request.get("system"))],
        "messages": [
            {"role": message.get("role"), "text": text}
            for message in messages(request)
            for text in texts(message.get("content"))
        ],
        "tools": [tool(offered) for offered in as_list(request.get("tools"))],
        "sent": sent(name),
    }


def texts(content: Json) -> list[str]:
    """One text per block, in order. The Messages API takes a string or blocks
    as `system` and as a message's content."""
    match content:
        case str():
            return [content]
        case _:
            return [text_in(block) for block in as_list(content)]


def text_in(block: Json) -> str:
    match block:
        case {"type": "text", "text": str(text)}:
            return text
        case {"type": "tool_result", "content": content}:
            return "\n".join(texts(content))
        case _:
            raise CaptureError(f"a block gives no text: {json.dumps(block)}")


def tool(offered: Json) -> Json:
    match offered:
        case {"name": name, "description": description, "input_schema": schema}:
            return {"name": name, "description": description, "schema": schema}
        case _:
            raise CaptureError(f"not a tool: {json.dumps(offered)}")


def as_list(value: Json) -> list[Json]:
    match value:
        case list():
            return value
        case _:
            raise CaptureError(f"not a list: {json.dumps(value)}")


def sent(name: Name) -> list[Json]:
    """What the capture should hold beside the installed texts and the client's
    own, written by hand: read from the capture, a lost line would not show."""
    briefed: Json = {"owner": "brief", "text": brief(name)}
    match name:
        case Role(role) if role == STATE_LED_ROLE:
            return [{"owner": "kernel", "text": LEAD_ROLE_START}, briefed]
        case Role() | PlainLead() | Lead():
            return [briefed]
        case FlowSkill(skill):
            begins: Json = {"owner": "kernel", "text": SKILL_START}
            return [begins, *typed(skill, brief(name))]
        case Skill(skill):
            return typed(skill, brief(name))


def typed(skill: str, arguments: str) -> list[Json]:
    """What the person's own line adds to a session."""
    briefed: Json = {"owner": "brief", "text": arguments}
    if skill in SKILLS_WITH_PLACEHOLDER:
        return [briefed]
    return [briefed, {"owner": "brief", "text": f"ARGUMENTS: {arguments}"}]


def brief(name: Name) -> str:
    """The name's own prompt. One word: a skill's `$1` or `$20` would swallow
    the next ones."""
    return f"CAPTURE-BRIEF-{label(name).replace('/', '-')}"


def label(name: Name) -> str:
    match name:
        case Role(role):
            return f"role/{role}"
        case PlainLead():
            return "lead/plain"
        case Lead(role):
            return f"lead/{role}"
        case FlowSkill(skill) | Skill(skill):
            return f"skill/{skill}"


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
