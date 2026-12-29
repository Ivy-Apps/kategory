"""claude-sessions: which Claude Code sessions run, and what they do, ask and said last.

    claude-sessions alive <session id>
    claude-sessions last-text <session id>
    claude-sessions live

Read only, from Claude's own files under ${CLAUDE_CONFIG_DIR:-~/.claude}.

`alive` prints a JSON line per live process of the session and exits 0, or 1
when none is. Its `address` is what SendMessage takes as `to`: a session id is
not. The key is absent when Claude recorded no socket, which never means dead.
`last-text` prints the session's last text, or exits 1 when it
has none. `live` prints one JSON object: `root`, the config dir it read, and
`sessions`, one per live process, so a session open in two is there twice.
Its `question` is the line its last turn ended on, its `title` the session's
name, its `since` when its present status began, in RFC 3339; each key is absent
when there is none. It exits 2 when it cannot judge one, and `sessions` then
holds the others.

Exit 1 is only ever a proven no: a caller starts a second session on it. So
whatever else goes wrong exits 2, "cannot tell", the reason on stderr.

Each running session keeps `sessions/<pid>.json`. That format is undocumented
(Claude Code 2.1.357): a shape not known here is "cannot tell" too. Claude
writes the file in place, so a reader can catch it half written. These files
and not `claude agents --json` tell what runs: Claude Code documents that a
live session can be missing there.
"""

import json
import os
import platform
import re
import subprocess
import sys
from collections.abc import Callable, Iterable, Iterator, Mapping, Sequence
from dataclasses import dataclass
from datetime import UTC, datetime, timedelta
from enum import StrEnum
from itertools import takewhile
from pathlib import Path
from typing import NewType
from uuid import UUID

from agent_hook import Json, JsonObject, SessionId, parse_json
from claude_adapter import (
    Prompt,
    last_text,
    lines_backwards,
    parse_model_line,
    turn_line,
)

Pid = NewType("Pid", int)

# When a process began, in the platform's words, which Claude records in
# `procStart`: clock ticks since boot on Linux, `ps -o lstart` on macOS.
StartTime = NewType("StartTime", str)

# What Claude's SendMessage takes as `to`: `uds:<socket path>`.
Address = NewType("Address", str)

# The session's name, which a person or Claude gave it.
Title = NewType("Title", str)


class Phase(StrEnum):
    BUSY = "busy"
    # The turn is over and a background shell still runs.
    SHELL = "shell"
    IDLE = "idle"
    # Claude's first write of the file names no status yet.
    STARTING = "starting"


@dataclass(frozen=True, slots=True)
class Waiting:
    """At a dialog, `reason` its kind in Claude's words."""

    reason: str


type Activity = Phase | Waiting


@dataclass(frozen=True, slots=True)
class Session:
    """A session whose process runs."""

    id: SessionId
    pid: Pid
    cwd: str
    activity: Activity
    address: Address | None
    title: Title | None
    since: datetime | None


@dataclass(frozen=True, slots=True)
class Dead:
    """A file whose process ended, or whose pid another process took."""


@dataclass(frozen=True, slots=True)
class Unjudged:
    """What cannot be told, and why."""

    reason: str


# The process table: None when no such process runs.
type Started = Callable[[Pid], StartTime | None | Unjudged]


@dataclass(frozen=True, slots=True)
class Question:
    line: str


@dataclass(frozen=True, slots=True)
class Told:
    """Exit 0. A doubt here is one that cannot change the answer."""

    out: tuple[str, ...]
    doubts: tuple[Unjudged, ...] = ()


@dataclass(frozen=True, slots=True)
class No:
    """Exit 1: proven, so it has no doubt to report."""


@dataclass(frozen=True, slots=True)
class CannotTell:
    """Exit 2, with the lines that hold all the same."""

    doubts: tuple[Unjudged, *tuple[Unjudged, ...]]
    out: tuple[str, ...] = ()


type Answer = Told | No | CannotTell


def main() -> None:
    try:
        match run(sys.argv[1:], config_dir(os.environ), started):
            case Told(out, doubts):
                exit_code = 0
            case No():
                out, doubts, exit_code = (), (), 1
            case CannotTell(doubts, out):
                exit_code = 2
        # Bytes: a lone surrogate, which JSON can carry, must not fail the print.
        text = "".join(line + "\n" for line in out)
        _ = sys.stdout.buffer.write(text.encode(errors="replace"))
        _ = sys.stdout.flush()
        for doubt in doubts:
            print(f"claude-sessions: {doubt.reason}", file=sys.stderr)
    except Exception as error:  # noqa: BLE001 - Python's own exit 1 would read as "dead"
        print(f"claude-sessions: {error!r}", file=sys.stderr)
        sys.exit(2)
    sys.exit(exit_code)


def config_dir(env: Mapping[str, str]) -> Path:
    return Path(env.get("CLAUDE_CONFIG_DIR") or Path.home() / ".claude")


def run(argv: Sequence[str], config: Path, started: Started) -> Answer:
    """Raises on what it cannot answer at all, bad usage included."""
    match argv:
        case ["alive", text]:
            return alive(parse_session_id(text), registered(config, started))
        case ["last-text", text]:
            return said_last(open_transcript(config, parse_session_id(text)))
        case ["live"]:
            return live(registered(config, started), config)
        case _:
            raise ValueError(
                "usage: claude-sessions alive <id> | last-text <id> | live"
            )


def parse_session_id(text: str) -> SessionId:
    """Only the form Claude writes: another spelling of a live id matches no
    file, so it would read as dead."""
    if str(UUID(text)) != text:
        raise ValueError(f"session id {text!r} is not a lowercase UUID")
    return SessionId(text)


def alive(session_id: SessionId, found: Sequence[Session | Unjudged]) -> Answer:
    doubts = [one for one in found if isinstance(one, Unjudged)]
    rows = tuple(
        alive_row(one)
        for one in found
        if isinstance(one, Session) and one.id == session_id
    )
    match rows, doubts:
        case [_, *_], _:
            return Told(rows, tuple(doubts))
        case _, [first, *rest]:
            return CannotTell((first, *rest))
        case _:
            return No()


def alive_row(session: Session) -> str:
    address = {} if session.address is None else {"address": session.address}
    return json.dumps(
        {
            "sessionId": session.id,
            "pid": session.pid,
            "activity": activity_json(session.activity),
            **address,
        }
    )


def said_last(transcript: Path | None | Unjudged) -> Answer:
    match transcript:
        case Unjudged():
            return CannotTell((transcript,))
        case None:
            return No()
        case Path():
            text = newest_text(lines_backwards(transcript))
            return No() if text is None else Told((text,))


def live(found: Sequence[Session | Unjudged], config: Path) -> Answer:
    sessions: list[Json] = []
    doubts: list[Unjudged] = []
    for one in found:
        match one if isinstance(one, Unjudged) else live_json(one, config):
            case Unjudged() as doubt:
                doubts.append(doubt)
            case told:
                sessions.append(told)
    out = (json.dumps({"root": str(config.absolute()), "sessions": sessions}),)
    match doubts:
        case [first, *rest]:
            return CannotTell((first, *rest), out)
        case _:
            return Told(out)


def live_json(session: Session, config: Path) -> JsonObject | Unjudged:
    match text_question(session, config):
        case Unjudged() as doubt:
            return doubt
        case question:
            return {
                "sessionId": session.id,
                "cwd": session.cwd,
                "activity": activity_json(session.activity),
                **({} if question is None else {"question": printable(question.line)}),
                **(
                    {} if session.title is None else {"title": printable(session.title)}
                ),
                **(
                    {}
                    if session.since is None
                    else {"since": session.since.isoformat(timespec="milliseconds")}
                ),
            }


def printable(text: str) -> str:
    """Without the lone surrogates JSON can carry, on which a strict reader
    refuses the whole object."""
    return text.encode(errors="replace").decode()


def text_question(session: Session, config: Path) -> Question | None | Unjudged:
    """None while its turn runs, or at a dialog: `activity` tells that one."""
    match session.activity:
        case Phase.IDLE | Phase.SHELL:
            return asked(session.id, config)
        case Phase.BUSY | Phase.STARTING | Waiting():
            return None


def asked(session_id: SessionId, config: Path) -> Question | None | Unjudged:
    match open_transcript(config, session_id):
        case Path() as transcript:
            return open_question(lines_backwards(transcript))
        case nothing:
            return nothing


def open_question(newest_first: Iterable[bytes]) -> Question | None:
    """The question the last turn's text ends on, from a transcript's lines
    newest first: it takes none before the turn's prompt."""
    turn = takewhile(lambda raw: turn_line(raw) != Prompt(), newest_first)
    text = newest_text(turn)
    return None if text is None else question_in(text)


def newest_text(newest_first: Iterable[bytes]) -> str | None:
    """The last text the session wrote; it takes no line before that one."""
    return last_text(
        line for raw in newest_first if (line := parse_model_line(raw)) is not None
    )


def question_in(text: str) -> Question | None:
    """The last line that ends in `?`, whatever markdown closes it."""
    return next(
        (
            Question(line.strip())
            for line in reversed(text.splitlines())
            if line.rstrip("*_` \t").endswith("?")
        ),
        None,
    )


def open_transcript(config: Path, session_id: SessionId) -> Path | None | Unjudged:
    """One that opens: lines_backwards reads one that does not as an empty one."""
    try:
        transcript = transcript_of(config, session_id)
        if transcript is not None:
            transcript.open("rb").close()
    except OSError as error:
        return Unjudged(f"the transcript of {session_id}: {error}")
    return transcript


def transcript_of(config: Path, session_id: SessionId) -> Path | None:
    """The newest when a copy sits in two projects. The glob skips a directory
    it may not read, so a transcript in there counts as none."""
    return max(
        (config / "projects").glob(f"*/{session_id}.jsonl"),
        key=lambda path: path.stat().st_mtime,
        default=None,
    )


def registered(config: Path, started: Started) -> list[Session | Unjudged]:
    """Every session whose process runs, and every file that cannot be judged."""
    return [
        one
        # Shorter names first: by pid.
        for path in sorted(
            registry_files(config), key=lambda path: (len(path.name), path.name)
        )
        if not isinstance(one := judge_file(path, started), Dead)
    ]


def registry_files(config: Path) -> Iterator[Path]:
    """Claude keeps `<pid>.<hash>.key` files there too."""
    return (
        path for path in (config / "sessions").iterdir() if path.name.endswith(".json")
    )


def judge_file(path: Path, started: Started) -> Session | Dead | Unjudged:
    match re.fullmatch(r"([1-9][0-9]*)\.json", path.name):
        case re.Match() as name:
            pid = Pid(int(name[1]))
            return judge(path, pid, started(pid))
        case None:
            return Unjudged(f"{path}: not named after a pid")


def judge(
    path: Path, pid: Pid, start: StartTime | None | Unjudged
) -> Session | Dead | Unjudged:
    match start:
        case None:
            return Dead()
        case Unjudged():
            return start
        case _:
            try:
                return parse_session(parse_json(path.read_bytes().decode()), pid, start)
            except FileNotFoundError:
                # Claude removes its own file as it exits.
                return Dead()
            except (OSError, ValueError) as error:
                return Unjudged(f"{path}: {error}")


def parse_session(record: Json, pid: Pid, start: StartTime) -> Session | Dead:
    """What the file says of the process with this pid, which began at `start`."""
    match record:
        case {"procStart": str(recorded)} if not same_start(recorded, start):
            return Dead()
        case {"procStart": str(), "sessionId": str(session_id), "cwd": str(cwd)}:
            return Session(
                parse_session_id(session_id),
                pid,
                cwd,
                parse_activity(record),
                parse_address(record),
                parse_title(record),
                parse_since(record),
            )
        case _:
            raise ValueError("no procStart, sessionId or cwd")


def same_start(recorded: str, start: StartTime) -> bool:
    """Raises unless both have one platform's form: only then does a difference
    prove another process."""
    match parse_start(recorded), parse_start(start):
        case (int() as then, int() as now) | (datetime() as then, datetime() as now):
            return then == now
        case _:
            raise ValueError(f"procStart {recorded!r} is not of the form {start!r}")


def parse_start(text: str) -> int | datetime:
    """Linux's ticks or macOS's five words, `Fri Dec  4 12:00:00 2026`."""
    if re.fullmatch(r"[0-9]+", text):
        return int(text)
    return datetime.strptime(text, "%a %b %d %H:%M:%S %Y").replace(tzinfo=UTC)


def parse_activity(record: JsonObject) -> Activity:
    match record.get("status"), record.get("waitingFor"):
        case None, _:
            return Phase.STARTING
        case "busy" | "shell" | "idle" as status, _:
            return Phase(status)
        case "waiting", str(reason):
            return Waiting(reason)
        case status, reason:
            raise ValueError(f"unknown status {status!r}, waitingFor {reason!r}")


def parse_address(record: JsonObject) -> Address | None:
    match record.get("messagingSocketPath"):
        case None:
            return None
        case str(path) if path:
            return Address(f"uds:{path}")
        case path:
            raise ValueError(f"unknown messagingSocketPath {path!r}")


def parse_title(record: JsonObject) -> Title | None:
    """No shape of it is a doubt: it only names the session for a person."""
    match record.get("name"):
        case str(name) if name.strip():
            return Title(name)
        case _:
            return None


def parse_since(record: JsonObject) -> datetime | None:
    """From milliseconds since 1970. No shape of it is a doubt: whether the
    session runs, and what it does, hold without it."""
    match record.get("statusUpdatedAt"):
        case int(milliseconds):
            try:
                return datetime(1970, 1, 1, tzinfo=UTC) + timedelta(
                    milliseconds=milliseconds
                )
            except OverflowError:
                return None
        case _:
            return None


def activity_json(activity: Activity) -> JsonObject:
    match activity:
        case Phase():
            return {"kind": activity.value}
        case Waiting(reason):
            return {"kind": "waiting", "for": reason}


# ---- The process table --------------------------------------------------------------


def started(pid: Pid) -> StartTime | None | Unjudged:
    match platform.system():
        case "Linux":
            return linux_started(pid)
        case "Darwin":
            return macos_started(pid)
        case system:
            return Unjudged(f"no process start times on {system}")


def linux_started(pid: Pid) -> StartTime | None | Unjudged:
    try:
        stat = Path(f"/proc/{pid}/stat").read_bytes()
    except (FileNotFoundError, ProcessLookupError):
        return None
    except OSError as error:
        return Unjudged(f"process {pid}: {error}")
    return parse_stat(stat)


# Field 22 of the line, `starttime`, counted from field 3, the first after the
# name: proc_pid_stat(5).
START_FIELD = 22 - 3


def parse_stat(stat: bytes) -> StartTime | None | Unjudged:
    """None for a zombie: it runs no more. The process's name may hold spaces,
    parentheses and any byte."""
    match stat.rpartition(b")")[2].split():
        case [b"Z" | b"X", *_]:
            return None
        case fields if len(fields) > START_FIELD:
            return StartTime(fields[START_FIELD].decode())
        case _:
            return Unjudged(f"unknown stat line {stat!r}")


def macos_started(pid: Pid) -> StartTime | None | Unjudged:
    """Claude records what this very call prints, so locale and zone matter."""
    ps = subprocess.run(
        ["/bin/ps", "-o", "lstart=", "-p", str(pid)],
        env={"LC_ALL": "C", "TZ": "UTC"},
        capture_output=True,
        text=True,
        check=False,
    )
    match ps.returncode, ps.stdout.strip(), ps.stderr.strip():
        case 0, str(start), _ if start:
            return StartTime(start)
        case 1, "", "":
            return None
        case code, _, error:
            return Unjudged(f"process {pid}: ps exited {code}: {error}")


if __name__ == "__main__":
    main()
