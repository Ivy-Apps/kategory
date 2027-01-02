"""Runs agy, and stops it when our hooks do not run.

    supervise.py --lead <name> --state <agy's state folder> --runs <n>
        --first-answer <seconds> --grace <seconds>
        -- <agy and our arguments> -- <user arguments>

agy says nothing when it runs without our hooks, so nothing would guard its
tools. This watches for the first sign of a hook in each conversation, until agy
ends: `/clear` starts a new one, which looks the lead up by name again.

It exits with agy's own code, 128+n when signal n ended agy or came before the
next run, 2 for a call it does not know, and 97 when it stopped agy over its
hooks. It then runs agy again, `--runs` times in all, unless the hooks worked
before in that run, stdin is not a terminal, as what was piped is gone, or the
project now replaces our agent. `agy` gets KATEGORY_LAUNCH_ID, new for each run,
and has to see the same XDG_STATE_HOME and HOME as this. After each run it removes
the address of that agy, which env.sh saved: the token in it is dead.

Two files of agy 1.6.5 tell it, both undocumented. The log at `--log-file`
names each conversation this agy sent a message in, on a resume, a `/clear` and
a `/fork` too. It names one that is only looked at in other words, which matters:
another agy may be running that one. The transcript holds the rows. A subagent is
in no log and not judged: it shares the hooks of its lead, which is.
"""

import os
import re
import signal
import subprocess
import sys
import termios
import time
from collections.abc import Callable, Generator, Iterable, Sequence
from contextlib import contextmanager, suppress
from dataclasses import dataclass, field, replace
from datetime import UTC, datetime, timedelta
from enum import Enum
from pathlib import Path
from types import FrameType
from typing import Protocol
from uuid import uuid4

from agent_names import (
    Agent,
    AgentName,
    BadArguments,
    Refused,
    checked_agent,
    places_here,
)
from agy_protocol import ConversationId, conversation_id
from agy_store import (
    LaunchId,
    Store,
    forget_address,
    open_store,
    parse_launch,
    read_launch,
)
from agy_transcript import parse_answers, parse_messages

HOOKS_DEAD = 97
TRANSCRIPT = ".system_generated/logs/transcript_full.jsonl"
POLL_SECONDS = 0.25
# How long after its line in the log a conversation may first be seen here. Rows
# older than that are another agy's, which had the conversation open before.
SEEN_WITHIN = timedelta(seconds=10)
SENT = re.compile(
    rb"^I[^\n]* server\.go:\d+\] Sending user message to conversation (\S+) ",
    re.MULTILINE,
)


# ---- The verdict -------------------------------------------------------------


@dataclass(frozen=True)
class Hooked:
    """A hook of ours ran in the conversation, in this run."""


# The next three: none has yet.


@dataclass(frozen=True)
class NotAsked:
    """No message of this run was seen in it."""


@dataclass(frozen=True)
class Asked:
    """`at` is the monotonic second its first message of this run was seen."""

    at: float


@dataclass(frozen=True)
class Answered:
    """agy answered in this run."""


@dataclass(frozen=True)
class Unreadable:
    """agy's files are not as we know them, which says nothing of the hooks."""

    reason: str


type Conversation = Hooked | NotAsked | Asked | Answered | Unreadable


class Cause(Enum):
    ANSWERED_WITHOUT_HOOK = "it answered and none of our hooks had run"
    NO_HOOK_IN_TIME = "it got a message and none of our hooks ran in time"


@dataclass(frozen=True)
class Waiting:
    pass


@dataclass(frozen=True)
class Healthy:
    pass


@dataclass(frozen=True)
class Dead:
    cause: Cause


type Verdict = Waiting | Healthy | Dead | Unreadable


def judge(
    conversations: Iterable[Conversation], now: float, first_answer: float
) -> Verdict:
    """One dead conversation is enough, whatever the others are."""
    verdicts = [_judge_one(each, now, first_answer) for each in conversations]
    return min(verdicts, key=_rank, default=Waiting())


def _rank(verdict: Verdict) -> int:
    """The lowest counts for the whole run."""
    match verdict:
        case Dead():
            return 0
        case Unreadable():
            return 1
        case Healthy():
            return 2
        case Waiting():
            return 3


def _judge_one(conversation: Conversation, now: float, first_answer: float) -> Verdict:
    match conversation:
        case Hooked():
            return Healthy()
        case Unreadable():
            return conversation
        case Answered():
            return Dead(Cause.ANSWERED_WITHOUT_HOOK)
        case Asked(at) if now - at >= first_answer:
            return Dead(Cause.NO_HOOK_IN_TIME)
        case NotAsked() | Asked():
            return Waiting()


# ---- What agy's files say ----------------------------------------------------


@dataclass
class _Seen:
    """`since`: rows before it are another agy's."""

    since: datetime
    asked: NotAsked | Asked = NotAsked()
    hooked: bool = False


@dataclass
class Watch:
    """One run's conversations. Made before agy starts, as it notes where each
    transcript ends."""

    state: Path
    store: Store
    launch: LaunchId
    clock: Callable[[], float]
    today: Callable[[], datetime]
    _ends: dict[ConversationId, int] = field(init=False)
    _seen: dict[ConversationId, _Seen] = field(init=False, default_factory=dict)

    def __post_init__(self) -> None:
        self._ends = {}
        for file in self.state.glob(f"brain/*/{TRANSCRIPT}"):
            # A folder with another name is no conversation, so none asks for it.
            with suppress(ValueError):
                self._ends[conversation_id(file.parents[2].name)] = file.stat().st_size

    @property
    def log(self) -> Path:
        return self.state / "log" / f"kategory-{self.launch}.log"

    def look(self) -> tuple[Conversation, ...]:
        try:
            self._read_log()
        except (OSError, ValueError) as error:
            return (Unreadable(str(error)),)
        return tuple(self._conversation(*each) for each in self._seen.items())

    def _read_log(self) -> None:
        """Adds the conversations it names now. A line half written has no space
        after its id yet, so it does not match."""
        try:
            log = self.log.read_bytes()
        except FileNotFoundError:
            return
        since = self.today() - SEEN_WITHIN
        for line in SENT.finditer(log):
            _ = self._seen.setdefault(conversation_id(line[1].decode()), _Seen(since))

    def _conversation(self, own: ConversationId, seen: _Seen) -> Conversation:
        # It stays so: another agy that opens the conversation later writes its
        # own launch id over ours.
        if seen.hooked:
            return Hooked()
        # The rows first. A hook writes its id before the model answers, so the
        # other order could see the answer and miss the id.
        rows = self._rows(own, seen)
        try:
            seen.hooked = read_launch(self.store, own) == self.launch
        except OSError as error:
            return Unreadable(str(error))
        return Hooked() if seen.hooked else rows

    def _rows(
        self, own: ConversationId, seen: _Seen
    ) -> NotAsked | Asked | Answered | Unreadable:
        try:
            with (self.state / "brain" / own / TRANSCRIPT).open("rb") as stream:
                # agy only appends to it, also after a `/rewind`.
                _ = stream.seek(self._ends.get(own, 0))
                new = stream.read()
            answers = [each.request.time for each in parse_answers(own, new)]
            messages = parse_messages(new)
        except (OSError, ValueError) as error:
            return Unreadable(str(error))
        if seen.asked == NotAsked() and any(time >= seen.since for time in messages):
            seen.asked = Asked(self.clock())
        return Answered() if any(time >= seen.since for time in answers) else seen.asked


# ---- One run -----------------------------------------------------------------


class Process(Protocol):
    """What is used of a subprocess.Popen."""

    def wait(self, timeout: float | None = None) -> int: ...
    def send_signal(self, sig: int, /) -> None: ...


@dataclass(frozen=True)
class Ended:
    """agy ended by itself. `unread` is why its hooks could not be checked."""

    code: int
    unread: str | None


@dataclass(frozen=True)
class Stopped:
    cause: Cause
    worked_before: bool


def watch_run(
    process: Process, watch: Watch, first_answer: float, grace: float
) -> Ended | Stopped:
    while True:
        # First, so that the last look comes after agy's end.
        code = _wait(process, POLL_SECONDS)
        conversations = watch.look()
        match judge(conversations, watch.clock(), first_answer), code:
            case Dead(cause), _:
                _stop(process, grace)
                return Stopped(cause, Hooked() in conversations)
            case Unreadable(reason), int():
                return Ended(code, reason)
            case Waiting() | Healthy(), int():
                return Ended(code, None)
            case Waiting() | Healthy() | Unreadable(), None:
                pass


def _stop(process: Process, grace: float) -> None:
    process.send_signal(signal.SIGTERM)
    if _wait(process, grace) is None:
        process.send_signal(signal.SIGKILL)
        _ = process.wait()


def _wait(process: Process, seconds: float) -> int | None:
    try:
        return process.wait(seconds)
    except subprocess.TimeoutExpired:
        return None


# ---- All runs ----------------------------------------------------------------


@dataclass(frozen=True)
class Limits:
    runs: int
    first_answer: float
    grace: float


@dataclass
class Signals:
    """Hands each signal on to agy, and keeps the last for between two runs."""

    received: int | None = None
    process: Process | None = None

    def install(self) -> None:
        for each in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP, signal.SIGQUIT):
            # As nohup left it: agy inherits that.
            if signal.getsignal(each) is not signal.SIG_IGN:
                _ = signal.signal(each, self.receive)

    def receive(self, number: int, _frame: FrameType | None = None) -> None:
        self.received = number
        if self.process is not None:
            self.process.send_signal(number)

    def started(self, process: Process) -> None:
        self.process = process
        # One that came while agy was being started.
        if self.received is not None:
            process.send_signal(self.received)

    def ended(self) -> None:
        self.process = None


def supervise(
    limits: Limits,
    signals: Signals,
    new_watch: Callable[[], Watch],
    start: Callable[[Watch], Process],
    names: Callable[[], Agent | BadArguments | Refused],
) -> int:
    run = 1
    while signals.received is None:
        watch = new_watch()
        with _terminal_kept():
            process = start(watch)
            signals.started(process)
            outcome = watch_run(process, watch, limits.first_answer, limits.grace)
            signals.ended()
        forget_address(watch.store, watch.launch)
        match outcome:
            case Ended(code, unread):
                if unread is not None:
                    _tell(f"Could not check that our hooks ran in agy: {unread}")
                return code if code >= 0 else 128 - code
            case Stopped(cause, worked_before):
                _tell(f"Stopped agy, run {run} of {limits.runs}: {cause.value}.")
        match _why_not_again(
            worked_before=worked_before, last=run == limits.runs, names=names
        ):
            case None:
                pass
            case why:
                _tell(f"It is not started again: {why}")
                return HOOKS_DEAD
        if signals.received is None:
            run += 1
            _tell(f"Starting run {run}.")
            _tell("Send your first message again, unless it was on the command line.")
    return 128 + signals.received


def _why_not_again(
    *,
    worked_before: bool,
    last: bool,
    names: Callable[[], Agent | BadArguments | Refused],
) -> str | None:
    if worked_before:
        return "our hooks had worked before in this run."
    if last:
        return "this was the last try."
    match names():
        case Agent():
            return None
        case Refused(reason) | BadArguments(reason):
            return reason


@contextmanager
def _terminal_kept() -> Generator[None]:
    """A killed agy leaves the terminal without echo and lines."""
    if not sys.stdin.isatty():
        yield
        return
    terminal = sys.stdin.fileno()
    modes = termios.tcgetattr(terminal)
    try:
        yield
    finally:
        # The terminal may be gone. And in the background, setting it would stop
        # us and change the shell's.
        with suppress(OSError, termios.error):
            if os.tcgetpgrp(terminal) == os.getpgrp():
                termios.tcsetattr(terminal, termios.TCSANOW, modes)


def _tell(text: str) -> None:
    print(text, file=sys.stderr, flush=True)


# ---- The command -------------------------------------------------------------


def main(argv: Sequence[str]) -> int:
    match argv:
        case ["--lead", lead, "--state", folder, "--runs", runs,
              "--first-answer", first_answer, "--grace", grace,
              "--", *command] if "--" in command:  # fmt: skip
            split = command.index("--")
            ours, users = command[:split], command[split + 1 :]
        case _:
            _tell("supervise.py: not a call it knows. Its first lines say how.")
            return 2
    try:
        limits = Limits(int(runs), float(first_answer), float(grace))
    except ValueError as error:
        _tell(f"supervise.py: {error}")
        return 2
    state = Path(folder)
    store = open_store(os.environ)
    (state / "log").mkdir(parents=True, exist_ok=True)

    def new_watch() -> Watch:
        launch = parse_launch(str(uuid4()))
        return Watch(state, store, launch, time.monotonic, lambda: datetime.now(UTC))

    def start(watch: Watch) -> Process:
        # Ours come first: a user's flag that lacks its value then takes none.
        return subprocess.Popen(
            [*ours, "--log-file", str(watch.log), *users],
            env=os.environ | {"KATEGORY_LAUNCH_ID": watch.launch},
        )

    signals = Signals()
    signals.install()
    return supervise(
        limits if sys.stdin.isatty() else replace(limits, runs=1),
        signals,
        new_watch,
        start,
        lambda: checked_agent(AgentName(lead), places_here(state), users),
    )


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
