"""beforeTool hook on shell and read: deny a read that puts over MAX_BYTES into context.

Reads a neutral event (agent_hook.py) on stdin. A shell command whose `cat` and
`git show rev:path` operands total over MAX_BYTES, or a read with no `limit` of
a text file over MAX_BYTES, is denied, the hint its reason. A read with an
`offset` counts only the bytes from that line on. Only shell reads whose output
reaches the screen count: one redirected to a file or piped into another
command dumps nothing into context, and heredoc bodies are data, not commands.
A bare `$(...)` counts as the screen. A quoted one, backticks and `<(...)` do
not: they feed an argument far more often than they print, such as a PR body.
Files agents are told to read in full are exempt: instruction files,
`.claude/rules/**/*.md` and anything in a skill. What is exempt is decided on
the path as typed, normalised but with links unfollowed: the guard stops
accidents, it is not a security boundary.

Everything else prints nothing, including any input this script does not
understand: the guard fails open.
"""

import glob
import os
import re
import subprocess
import sys
from collections.abc import Iterator
from itertools import islice
from pathlib import Path

from agent_hook import (
    BeforeTool,
    Deny,
    Tool,
    emit_result,
    parse_event,
)
from bash_commands import Parsed, Simple, Sink, Unparsable, parse

MAX_BYTES = int("@readBytes@")
SHOWN = {Sink.SCREEN, Sink.BARE_SUBSTITUTION}
BASH_HINT = (
    "Blocked: this reads {size} bytes in one command. "
    "rg -n first, then Read the range with offset and limit."
)
READ_HINT = (
    "Blocked: this Read takes {size} bytes. "
    "rg -n first, then Read with offset and limit."
)
INSTRUCTIONS = {"AGENTS.md", "CLAUDE.md", "SKILL.md"}
# frontend' instruction prose, and each profile's.
INSTRUCTION_FILE = re.compile(
    r"(?:.*/)?(?:instructions|profiles/[^/]+)/(?:agent|lead)\.md"
)
RULE_FILE = re.compile(r"(?:.*/)?\.claude/rules/.+\.md")
SKILL_FILE = re.compile(r"(?:.*/)?skills/[^/]+/.+")
# The read tool renders these for the model: their bytes are not text in context.
MEDIA = {".gif", ".jpeg", ".jpg", ".pdf", ".png", ".webp"}


def main() -> None:
    try:
        reason = deny_reason(sys.stdin.read())
    except Exception:  # noqa: BLE001 - any failure must let the call through
        sys.exit(0)
    match reason:
        case str():
            print(emit_result(Deny(reason)))
        case None:
            pass


def deny_reason(event: str) -> str | None:
    match parse_event(event):
        case BeforeTool(
            tool=Tool.READ, cwd=cwd, input={"file_path": str(path)} as read
        ):
            if read.get("limit") is not None:
                return None
            offset = read.get("offset")
            first = offset if isinstance(offset, int) else 1
            return too_big(read_size(resolve(str(cwd), path), first), READ_HINT)
        case BeforeTool(tool=Tool.SHELL, cwd=cwd, input={"command": str(command)}):
            return too_big(shell_size(command, str(cwd)), BASH_HINT)
        case _:
            return None


def too_big(size: int, hint: str) -> str | None:
    return hint.format(size=size) if size > MAX_BYTES else None


def read_size(path: str, first: int) -> int:
    """What a Read of this normalised path from line `first`, 1-based, to the
    end puts into context, 0 where it is exempt."""
    # Not Path.suffix: at Python 3.13 it calls a file named `..png` an image.
    media = os.path.splitext(path)[1].lower() in MEDIA  # noqa: PTH122
    if media or is_exempt(path) or not is_file(path):
        return 0
    with Path(path).open("rb") as file:
        before = sum(len(line) for line in islice(file, max(first - 1, 0)))
    return Path(path).stat().st_size - before


def resolve(cwd: str, path: str) -> str:
    """Normalised, with `..` collapsed lexically: links stay unfollowed."""
    return os.path.normpath(Path(cwd) / expand_home(path))


def expand_home(path: str) -> str:
    """An unknown `~name` stays as typed, one more path that names no file.

    Path.expanduser raises on it instead, and that would fail the call open.
    """
    return os.path.expanduser(path)  # noqa: PTH111


def is_file(path: str) -> bool:
    """False for any path that cannot be stat'ed.

    Path.is_file raises on a denied or over-long path, which would fail open.
    """
    return os.path.isfile(path)  # noqa: PTH113


def is_exempt(path: str) -> bool:
    """Whether agents are told to read this normalised path in full."""
    return (
        Path(path).name in INSTRUCTIONS
        or bool(INSTRUCTION_FILE.fullmatch(path))
        or bool(RULE_FILE.fullmatch(path))
        or bool(SKILL_FILE.fullmatch(path))
    )


def shell_size(command: str, cwd: str) -> int:
    """0 for a command that does not parse: the guard fails open."""
    match parse(command):
        case Parsed(commands):
            return sum(reads(commands, cwd))
        case Unparsable():
            return 0


def reads(commands: tuple[Simple, ...], cwd: str) -> Iterator[int]:
    """What these show, skipping unknown files and exempt sizes.

    A `cd` moves the directory for every later command, whatever operator
    joins them. A `cd` that would fail leaves a directory that does not exist,
    so nothing after it is found or counted: the guard fails open.
    """
    for simple in commands:
        match (simple.words, simple.sink in SHOWN):
            case (["cd"], _):
                cwd = expand_home("~")
            case (["cd", target], _):
                cwd = resolve(cwd, target)
            case ([*words], True):
                yield from shown(words, cwd)
            case _:
                pass


def shown(words: list[str], cwd: str) -> Iterator[int]:
    """What one command printing to the screen shows."""
    match words:
        case ["cat", *args]:
            for pattern in operands(args):
                yield from file_sizes(cwd, pattern)
        case ["git", "-C", repo, "show", *args]:
            yield from blob_sizes(str(Path(cwd) / repo), operands(args))
        case ["git", "show", *args]:
            yield from blob_sizes(cwd, operands(args))
        case _:
            pass


def operands(args: list[str]) -> list[str]:
    return [a for a in args if not a.startswith("-")]


def file_sizes(cwd: str, pattern: str) -> Iterator[int]:
    for found in files(cwd, pattern):
        if not is_exempt(found):
            yield Path(found).stat().st_size


def files(cwd: str, pattern: str) -> list[str]:
    """The files an operand names: a glob may name several."""
    path = resolve(cwd, pattern)
    # Path.glob refuses the absolute pattern `resolve` returns.
    return [found for found in glob.glob(path) or [path] if is_file(found)]  # noqa: PTH207


def blob_sizes(repo: str, args: list[str]) -> Iterator[int]:
    for arg in args:
        match arg.partition(":"):
            case (rev, ":", path) if path and not is_exempt(os.path.normpath(path)):
                yield object_size(repo, f"{rev}:{path}")
            case _:
                pass


def object_size(repo: str, spec: str) -> int:
    """The blob's size, 0 for one git cannot find: the guard fails open.

    The agent may not trust the repository, so git runs none of its commands.
    A `:path` spec reads the index, which runs the config's `core.fsmonitor`,
    and a partial clone's lazy fetch could run a remote helper or
    `core.sshCommand`: both are off.
    """
    result = subprocess.run(
        ["@git@", "-c", "core.fsmonitor=false", "-C", repo, "cat-file", "-s", spec],
        capture_output=True,
        text=True,
        check=False,
        env=os.environ | {"GIT_NO_LAZY_FETCH": "1"},
    )
    return int(result.stdout) if result.returncode == 0 else 0


if __name__ == "__main__":
    main()
