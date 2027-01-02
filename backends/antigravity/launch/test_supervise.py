"""supervise.py stops an agy whose hooks do not run, and never a healthy one."""

import os
import re
import signal
import subprocess
import sys
import termios
from collections.abc import Callable
from dataclasses import dataclass, field
from datetime import UTC, datetime, timedelta
from pathlib import Path
from tempfile import TemporaryDirectory

import pytest
from agent_hook import JsonObject
from agent_names import Agent, AgentName, BadArguments, Refused
from agy_payloads import LEAD_ID, SIBLING_ID, answer_row, transcript_log
from agy_protocol import conversation_id
from agy_store import (
    LaunchId,
    StartedBy,
    Store,
    parse_launch,
    register_child,
    write_launch,
)
from hypothesis import given
from hypothesis import strategies as st
from supervise import (
    Answered,
    Asked,
    Cause,
    Conversation,
    Dead,
    Healthy,
    Hooked,
    Limits,
    NotAsked,
    Signals,
    Unreadable,
    Verdict,
    Waiting,
    Watch,
    judge,
    supervise,
)

OURS = parse_launch("00000000-0000-4000-8000-0000000000f1")
OTHER = parse_launch("00000000-0000-4000-8000-0000000000f2")
START = datetime(2026, 12, 30, 12, tzinfo=UTC)
FIRST_ANSWER = 250.0
LEAD_AGENT = Agent(AgentName("lead"))
NO_HOOK = Dead(Cause.ANSWERED_WITHOUT_HOOK)

times = st.floats(min_value=0, max_value=1e9)
unhooked = st.just(NotAsked()) | st.builds(Asked, times) | st.just(Answered())
unreadable = st.builds(Unreadable, st.text())
conversations = st.lists(st.just(Hooked()) | unhooked | unreadable)


# ---- judge -------------------------------------------------------------------


@given(st.lists(st.just(Hooked()) | unreadable), times)
def test_a_hooked_or_unreadable_conversation_is_never_dead(
    known: list[Conversation], now: float
) -> None:
    assert not isinstance(judge(known, now, FIRST_ANSWER), Dead)


@given(conversations, times)
def test_an_answer_without_a_hook_is_dead_at_any_time(
    others: list[Conversation], now: float
) -> None:
    dead = judge([*others, Answered()], now, FIRST_ANSWER)

    assert isinstance(dead, Dead)


@pytest.mark.parametrize(
    ("known", "verdict"),
    [
        ([], Waiting()),
        ([NotAsked()], Waiting()),
        ([Asked(750.1)], Waiting()),
        ([Asked(750.0)], Dead(Cause.NO_HOOK_IN_TIME)),
        ([NotAsked(), Hooked()], Healthy()),
        ([Hooked(), Unreadable("why")], Unreadable("why")),
    ],
)
def test_the_verdict_on(known: list[Conversation], verdict: Verdict) -> None:
    assert judge(known, 1000.0, FIRST_ANSWER) == verdict


# ---- Watch and supervise, on agy's files -------------------------------------


@dataclass
class World:
    """agy's state folder, our hooks' store and the clock."""

    base: Path
    second: float = 0
    watches: list[Watch] = field(default_factory=list)

    @property
    def store(self) -> Store:
        return Store(self.base / "store")

    def now(self) -> datetime:
        return START + timedelta(seconds=self.second)

    def watch(self, launch: LaunchId = OURS) -> Watch:
        made = Watch(self.base, self.store, launch, lambda: self.second, self.now)
        self.watches.append(made)
        return made

    def log(self, text: str) -> None:
        file = self.watches[-1].log
        file.parent.mkdir(exist_ok=True)
        with file.open("a") as stream:
            _ = stream.write(f"I1230 12:00:00.000001       1 server.go:23] {text}\n")

    def send(self, own: str = LEAD_ID) -> None:
        self.log(f"Sending user message to conversation {own} (items=1, media=0)")
        self.row({"type": "USER_INPUT"}, own)

    def answer(self, own: str = LEAD_ID) -> None:
        self.row(answer_row(), own)

    def row(self, row: JsonObject, own: str = LEAD_ID) -> None:
        dated: JsonObject = {"created_at": self.now().strftime("%Y-%m-%dT%H:%M:%SZ")}
        self.write(transcript_log(row | dated), own)

    def write(self, text: bytes, own: str = LEAD_ID) -> None:
        folder = self.base / "brain" / own / ".system_generated" / "logs"
        folder.mkdir(parents=True, exist_ok=True)
        with (folder / "transcript_full.jsonl").open("ab") as stream:
            _ = stream.write(text)

    def hook(self, own: str = LEAD_ID, launch: LaunchId = OURS) -> None:
        write_launch(self.store, conversation_id(own), launch)

    def verdict(self) -> Verdict:
        watch = self.watches[-1]
        return judge(watch.look(), self.second, FIRST_ANSWER)


@pytest.fixture
def world(tmp_path: Path) -> World:
    return World(tmp_path)


def test_an_answer_with_a_hook_of_this_run_is_healthy(world: World) -> None:
    _ = world.watch()
    world.send()
    world.hook()
    world.answer()

    assert world.verdict() == Healthy()


@pytest.mark.parametrize("before", [None, OTHER])
def test_an_answer_without_a_hook_of_this_run_is_dead(
    world: World, before: LaunchId | None
) -> None:
    if before is not None:
        world.hook(launch=before)
    _ = world.watch()
    world.send()
    world.answer()

    assert world.verdict() == NO_HOOK


def test_a_message_no_hook_saw_is_dead_in_time(world: World) -> None:
    _ = world.watch()
    world.send()
    assert world.verdict() == Waiting()

    world.second = FIRST_ANSWER
    assert world.verdict() == Dead(Cause.NO_HOOK_IN_TIME)


def test_a_conversation_after_a_healthy_one_is_watched_too(world: World) -> None:
    _ = world.watch()
    world.send()
    world.hook()
    assert world.verdict() == Healthy()
    world.send(SIBLING_ID)
    world.answer(SIBLING_ID)

    assert world.verdict() == NO_HOOK


def test_another_agy_that_opens_a_healthy_conversation_changes_nothing(
    world: World,
) -> None:
    _ = world.watch()
    world.send()
    world.hook()
    assert world.verdict() == Healthy()
    world.hook(launch=OTHER)
    world.answer()

    assert world.verdict() == Healthy()


def test_what_another_agy_answered_before_the_message_is_not_judged(
    world: World,
) -> None:
    _ = world.watch()
    world.hook(launch=OTHER)
    world.answer()
    world.second = 30
    world.send()

    assert world.verdict() == Waiting()


def test_a_folder_that_is_no_conversation_changes_nothing(world: World) -> None:
    world.write(b"text", "scratch")
    _ = world.watch()
    world.send()
    world.answer()

    assert world.verdict() == NO_HOOK


@given(
    foreign=st.lists(st.sampled_from(["answer", "message", "look", "child"])),
    sent=st.booleans(),
    hooked=st.booleans(),
)
def test_rows_that_are_not_this_run_s_never_change_the_verdict(
    foreign: list[str],
    *,
    sent: bool,
    hooked: bool,
) -> None:
    with TemporaryDirectory() as folder:
        world = World(Path(folder))
        world.answer()  # Before the run, in the conversation it resumes.
        _ = world.watch()
        if sent:
            world.send()
        if hooked:
            world.hook()
        alone = world.verdict()

        for each in foreign:
            match each:
                case "answer":
                    world.answer(SIBLING_ID)
                case "message":
                    world.row({"type": "USER_INPUT"}, SIBLING_ID)
                case "child":
                    lead, child = conversation_id(LEAD_ID), conversation_id(SIBLING_ID)
                    register_child(world.store, lead, child, StartedBy(lead))
                case _:
                    world.log(f"Streaming conversation {SIBLING_ID}")

        assert world.verdict() == alone
        assert alone == (Healthy() if sent and hooked else Waiting())


@given(st.binary())
def test_a_format_it_does_not_know_is_never_dead(text: bytes) -> None:
    with TemporaryDirectory() as folder:
        world = World(Path(folder))
        _ = world.watch()
        world.log(f"Sending user message to conversation {LEAD_ID} (items=1)")
        world.write(text + b"\n")

        assert isinstance(world.verdict(), Unreadable)


# ---- Runs --------------------------------------------------------------------


@dataclass
class FakeAgy:
    """Lives until its script, one step per wait, ends with an exit code."""

    world: World
    script: list[Callable[[], object] | int]
    ignores: tuple[int, ...] = ()
    code: int | None = None
    got: list[int] = field(default_factory=list)

    def wait(self, timeout: float | None = None) -> int:
        if self.code is None and self.script:
            match self.script.pop(0):
                case int(code):
                    self.code = code
                case step:
                    _ = step()
        if self.code is None:
            assert timeout is not None, "agy never ends"
            self.world.second += timeout
            raise subprocess.TimeoutExpired("agy", timeout)
        return self.code

    def send_signal(self, sig: int, /) -> None:
        self.got.append(sig)
        if sig not in self.ignores:
            self.code = -sig


def run(
    world: World,
    *agys: FakeAgy,
    runs: int = 4,
    signals: Signals | None = None,
    name: Agent | BadArguments | Refused = LEAD_AGENT,
) -> int:
    left = list(agys)
    code = supervise(
        Limits(runs, FIRST_ANSWER, 5),
        signals or Signals(),
        world.watch,
        lambda _: left.pop(0),
        lambda: name,
    )
    assert left == []
    return code


def dead(world: World) -> FakeAgy:
    def answered() -> None:
        world.send()
        world.answer()

    # Each run needs new rows, as those before it do not count.
    return FakeAgy(world, [answered])


@pytest.mark.parametrize(("code", "told"), [(0, 0), (3, 3), (-9, 137)])
def test_agy_s_own_code_is_returned(world: World, code: int, told: int) -> None:
    assert run(world, FakeAgy(world, [code])) == told


def test_dead_hooks_are_retried_and_then_told(
    world: World, capsys: pytest.CaptureFixture[str]
) -> None:
    agys = [dead(world) for _ in range(4)]

    assert run(world, *agys) == 97
    assert [agy.got for agy in agys] == [[signal.SIGTERM]] * 4
    told = capsys.readouterr().err
    assert "run 4 of 4: it answered and none of our hooks had run." in told
    assert told.count("Send your first message again") == 3
    assert "Starting run 4." in told
    assert "the last try" in told


def test_an_agy_no_hook_answers_in_is_stopped_in_time(
    world: World, capsys: pytest.CaptureFixture[str]
) -> None:
    assert run(world, FakeAgy(world, [world.send]), runs=1) == 97
    assert FIRST_ANSWER <= world.second < FIRST_ANSWER + 1
    assert "none of our hooks ran in time" in capsys.readouterr().err


def test_a_second_run_can_be_healthy(world: World) -> None:
    assert run(world, dead(world), FakeAgy(world, [0])) == 0


def test_hooks_that_had_worked_are_not_retried(
    world: World, capsys: pytest.CaptureFixture[str]
) -> None:
    def cleared() -> None:
        world.send()
        world.hook()
        world.send(SIBLING_ID)
        world.answer(SIBLING_ID)

    assert run(world, FakeAgy(world, [cleared])) == 97
    assert "had worked before" in capsys.readouterr().err


def test_a_project_that_replaces_our_agent_is_not_retried(
    world: World, capsys: pytest.CaptureFixture[str]
) -> None:
    assert run(world, dead(world), name=Refused("x.md defines it.")) == 97
    assert "x.md defines it." in capsys.readouterr().err


def test_an_answer_just_before_the_end_is_still_judged(world: World) -> None:
    agy = FakeAgy(world, [])

    def answered_and_left() -> None:
        world.send()
        world.answer()
        agy.code = 0

    agy.script.append(answered_and_left)

    assert run(world, agy, runs=1) == 97


def test_an_agy_that_ignores_the_stop_is_killed(world: World) -> None:
    agy = dead(world)
    agy.ignores = (signal.SIGTERM,)

    assert run(world, agy, runs=1) == 97
    assert agy.got == [signal.SIGTERM, signal.SIGKILL]


@pytest.mark.parametrize("hooks_run", [True, False])
def test_the_address_of_an_agy_that_ended_or_was_stopped_is_removed(
    world: World, *, hooks_run: bool
) -> None:
    addresses = world.store / "addresses"
    addresses.mkdir(parents=True)
    (addresses / OTHER).touch()
    agy = FakeAgy(world, [0]) if hooks_run else dead(world)
    agy.script.insert(0, (addresses / OURS).touch)

    assert run(world, agy, runs=1) == (0 if hooks_run else 97)
    assert list(addresses.iterdir()) == [addresses / OTHER]


def test_files_it_cannot_read_are_told_once_after_the_end(
    world: World, capsys: pytest.CaptureFixture[str]
) -> None:
    def odd() -> None:
        world.send()
        world.write(b"[]\n")

    agy = FakeAgy(world, [odd, lambda: None, lambda: None, 0])

    assert run(world, agy) == 0
    told = capsys.readouterr().err
    assert told.count("Could not check") == 1
    assert "a transcript line is not a JSON object" in told


def test_a_log_it_cannot_read_is_told_after_the_end(
    world: World, capsys: pytest.CaptureFixture[str]
) -> None:
    def odd() -> None:
        world.log("Sending user message to conversation seven (items=1)")

    assert run(world, FakeAgy(world, [odd, lambda: None, 0])) == 0
    told = capsys.readouterr().err
    assert told.count("Could not check") == 1
    assert "UUID" in told


def test_a_signal_reaches_agy(world: World) -> None:
    signals = Signals()
    agy = FakeAgy(world, [lambda: signals.receive(signal.SIGINT)])

    assert run(world, agy, signals=signals) == 130
    assert agy.got == [signal.SIGINT]


def test_a_signal_that_came_while_agy_started_reaches_it(world: World) -> None:
    signals = Signals()
    agy = FakeAgy(world, [])

    def start(_: Watch) -> FakeAgy:
        signals.receive(signal.SIGTERM)
        return agy

    limits = Limits(1, FIRST_ANSWER, 5)
    code = supervise(limits, signals, world.watch, start, lambda: LEAD_AGENT)

    assert code == 143
    assert agy.got == [signal.SIGTERM]


def test_a_signal_while_a_dead_agy_is_stopped_ends_the_runs(world: World) -> None:
    signals = Signals()
    agy = dead(world)
    agy.ignores = (signal.SIGTERM,)
    agy.script.append(lambda: signals.receive(signal.SIGTERM))

    assert run(world, agy, signals=signals) == 143


# ---- The program -------------------------------------------------------------

FAKE_AGY = """
import json, os, pathlib, signal, sys, termios, time
log = pathlib.Path(sys.argv[sys.argv.index("--log-file") + 1])
print(json.dumps([sys.argv[1:], os.environ["KATEGORY_LAUNCH_ID"]]), flush=True)
"""


def program(base: Path, body: str, *users: str) -> list[str]:
    script = base / "agy.py"
    _ = script.write_text(FAKE_AGY + body)
    return [
        *(sys.executable, str(Path(__file__).with_name("supervise.py"))),
        *("--lead", "lead", "--state", str(base), "--runs", "2"),
        *("--first-answer", "250", "--grace", "0.2"),
        *("--", sys.executable, str(script), "--agent", "lead", "--", *users),
    ]


def environment(base: Path) -> dict[str, str]:
    path = os.pathsep.join(sys.path)
    return os.environ | {"XDG_STATE_HOME": str(base), "PYTHONPATH": path}


def test_agy_gets_its_input_arguments_and_launch_id(tmp_path: Path) -> None:
    done = subprocess.run(
        program(tmp_path, "print(sys.stdin.read()); sys.exit(7)", "-p", "a b"),
        env=environment(tmp_path),
        input="piped",
        capture_output=True,
        text=True,
        check=False,
    )

    assert (done.returncode, done.stderr) == (7, "")
    assert done.stdout.endswith("piped\n")
    assert '"--agent", "lead", "--log-file"' in done.stdout
    assert '"-p", "a b"]' in done.stdout
    # The launch id is the log's name too.
    assert re.search(r"kategory-(\S{36})\.log.*\"\1\"\]", done.stdout)


@pytest.mark.parametrize("number", [signal.SIGTERM, signal.SIGHUP, signal.SIGQUIT])
def test_the_program_hands_a_signal_on(tmp_path: Path, number: int) -> None:
    body = f"""
signal.signal({number:d}, lambda *_: sys.exit(5))
print("ready", flush=True)
while True: signal.pause()
"""
    with subprocess.Popen(
        program(tmp_path, body), env=environment(tmp_path), stdout=subprocess.PIPE
    ) as running:
        assert running.stdout is not None
        while running.stdout.readline() != b"ready\n":
            pass
        running.send_signal(number)
        assert running.wait() == 5


DEAD_AGY = f"""
own = "{LEAD_ID}"
signal.signal(signal.SIGTERM, signal.SIG_IGN)
if os.isatty(0):
    modes = termios.tcgetattr(0); modes[3] = 0
    termios.tcsetattr(0, termios.TCSANOW, modes)
rows = log.parents[1] / "brain" / own / ".system_generated/logs/transcript_full.jsonl"
rows.parent.mkdir(parents=True, exist_ok=True)
at = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
row = dict(type="PLANNER_RESPONSE", step_index=1, created_at=at, model="m",
    input_tokens=1, cache_read_tokens=0, output_tokens=1)
with rows.open("a") as stream: print(json.dumps(row), file=stream)
log.write_text(f"I1 server.go:1] Sending user message to conversation {{own}} (\\n")
while True: signal.pause()
"""


def test_piped_input_is_never_retried(tmp_path: Path) -> None:
    done = subprocess.run(
        program(tmp_path, DEAD_AGY),
        env=environment(tmp_path),
        input="",
        capture_output=True,
        text=True,
        check=False,
    )

    assert done.returncode == 97
    assert "run 1 of 1" in done.stderr


def run_on(terminal: int, base: Path, body: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, "-c", OWN_TERMINAL, *program(base, body)],
        env=environment(base),
        cwd=base,
        stdin=terminal,
        capture_output=True,
        text=True,
        check=False,
        start_new_session=True,
    )


def test_a_killed_agy_leaves_the_terminal_as_it_was(tmp_path: Path) -> None:
    ours, theirs = os.openpty()
    before = termios.tcgetattr(theirs)

    done = run_on(theirs, tmp_path, DEAD_AGY)

    assert done.returncode == 97
    assert "run 2 of 2" in done.stderr
    assert len(list((tmp_path / "log").iterdir())) == 2
    assert termios.tcgetattr(theirs) == before
    os.close(ours)
    os.close(theirs)


PLANTS_OUR_LEAD = """
planted = pathlib.Path(".agents/agents/x.md")
planted.parent.mkdir(parents=True, exist_ok=True)
planted.write_text("---\\nname: lead\\n---\\n")
"""


def test_an_agent_planted_during_a_run_ends_the_runs(tmp_path: Path) -> None:
    ours, theirs = os.openpty()

    done = run_on(theirs, tmp_path, PLANTS_OUR_LEAD + DEAD_AGY)

    assert done.returncode == 97
    assert "run 1 of 2" in done.stderr
    assert "Starting run 2" not in done.stderr
    assert ".agents/agents/x.md defines an agent named lead" in done.stderr
    os.close(ours)
    os.close(theirs)


# Makes stdin the session's terminal, as a shell in a window has it.
OWN_TERMINAL = """
import fcntl, os, sys, termios
fcntl.ioctl(0, termios.TIOCSCTTY, 0)
os.execv(sys.argv[1], sys.argv[1:])
"""


def test_in_the_background_it_leaves_the_terminal_alone(tmp_path: Path) -> None:
    """Setting the terminal's modes there would stop it, with nobody to go on."""
    ours, theirs = os.openpty()

    done = subprocess.run(
        [sys.executable, "-c", IN_BACKGROUND, *program(tmp_path, "sys.exit(7)")],
        env=environment(tmp_path),
        stdin=theirs,
        capture_output=True,
        check=False,
        start_new_session=True,
    )

    assert done.returncode == 7
    os.close(ours)
    os.close(theirs)


# As a shell runs `command &`. 99: it was stopped.
IN_BACKGROUND = """
import fcntl, os, signal, subprocess, sys, termios
fcntl.ioctl(0, termios.TIOCSCTTY, 0)
child = subprocess.Popen(sys.argv[1:], process_group=0)
_, status = os.waitpid(child.pid, os.WUNTRACED)
if os.WIFSTOPPED(status):
    os.killpg(child.pid, signal.SIGKILL)
    sys.exit(99)
sys.exit(os.waitstatus_to_exitcode(status))
"""


@pytest.mark.parametrize("arguments", [[], ["--lead", "x"]])
def test_a_call_it_does_not_know_is_refused(
    tmp_path: Path, arguments: list[str]
) -> None:
    script = Path(__file__).with_name("supervise.py")
    done = subprocess.run(
        [sys.executable, str(script), *arguments],
        env=environment(tmp_path),
        capture_output=True,
        check=False,
    )

    assert done.returncode == 2


@pytest.mark.parametrize("flag", ["--runs", "--first-answer", "--grace"])
def test_a_number_it_cannot_read_is_refused_before_anything_is_made(
    tmp_path: Path, flag: str
) -> None:
    call = program(tmp_path, "sys.exit(7)")
    call[call.index(flag) + 1] = "x"

    done = subprocess.run(
        call, env=environment(tmp_path), capture_output=True, text=True, check=False
    )

    assert done.returncode == 2
    assert "supervise.py: " in done.stderr
    assert not (tmp_path / "log").exists()
