"""claude-sessions over a synthetic config dir and a fake process table."""

import json
import os
import subprocess
from collections.abc import Iterator, Mapping
from datetime import UTC, datetime, timedelta
from pathlib import Path
from tempfile import TemporaryDirectory

import pytest
from agent_hook import Json, JsonObject
from claude_sessions import (
    Answer,
    CannotTell,
    No,
    Pid,
    Question,
    StartTime,
    Told,
    Unjudged,
    newest_text,
    open_question,
    parse_stat,
    run,
    started,
)
from hypothesis import given
from hypothesis import strategies as st
from transcript_fixtures import (
    bash,
    model_call,
    prompt,
    reply,
    tool_result,
    write_transcript,
)

SESSION = "00000000-0000-4000-8000-000000000001"
OTHER = "00000000-0000-4000-8000-000000000002"
QUESTION = "**Q: Ship it now, or wait for the review?**"
NOON = "2026-12-04T12:00:00.000Z"
LATER = "2026-12-04T12:01:00.000Z"
# One moment, as Claude records it and as `live` prints it.
STATUS_SINCE: JsonObject = {"statusUpdatedAt": 1796385600250}
SINCE = "2026-12-04T12:00:00.250+00:00"
EPOCH = datetime(1970, 1, 1, tzinfo=UTC)
# A start time as macOS writes it; Linux writes a number.
MACOS_START = "Fri Dec  4 12:00:00 2026"
# The answers the kernel's SessionsSpec reads: sessions-alive.json, their pid 7,
# and sessions-live.json, their root /config.
KERNEL_READS = Path(__file__).parents[3] / "agents" / "kernel" / "test" / "golden"


def record(session: str = SESSION, start: str = "100", **more: str) -> JsonObject:
    return {"sessionId": session, "procStart": start, "cwd": "/work", **more}


def register(config: Path, files: Mapping[int, JsonObject | str]) -> None:
    """Writes each pid's registry file: a record, or raw text for a broken one."""
    (config / "sessions").mkdir()
    for pid, content in files.items():
        text = content if isinstance(content, str) else json.dumps(content)
        _ = (config / "sessions" / f"{pid}.json").write_text(text)


def said(config: Path, *lines: JsonObject, session: str = SESSION) -> Path:
    path = config / "projects" / "-work" / f"{session}.jsonl"
    write_transcript(path, list(lines))
    return path


def unopenable_transcript(config: Path) -> None:
    """A directory in its place: the tests may run as root, whom no file mode stops."""
    (config / "projects" / "-work" / f"{SESSION}.jsonl").mkdir(parents=True)


def ask(
    config: Path, *argv: str, running: Mapping[int, str | Unjudged] | None = None
) -> Answer:
    """What the program answers while the processes of `running` run."""

    def table(pid: Pid) -> StartTime | None | Unjudged:
        match (running or {}).get(pid):
            case str(start):
                return StartTime(start)
            case other:
                return other

    return run(argv, config, table)


def rows(answer: Answer) -> list[JsonObject]:
    assert not isinstance(answer, No)
    return [json.loads(line) for line in answer.out]


def live(answer: Answer) -> list[JsonObject]:
    """The sessions `live` lists, whole or beside a doubt."""
    [told] = rows(answer)
    sessions = told["sessions"]
    assert isinstance(sessions, list)
    return [one for one in sessions if isinstance(one, dict)]


def pids(answer: Answer) -> list[object]:
    return [row["pid"] for row in rows(answer)]


@pytest.mark.parametrize(
    ("status", "activity"),
    [
        ({"status": "busy"}, {"kind": "busy"}),
        ({"status": "shell"}, {"kind": "shell"}),
        ({"status": "idle"}, {"kind": "idle"}),
        (
            {"status": "waiting", "waitingFor": "input needed"},
            {"kind": "waiting", "for": "input needed"},
        ),
        ({}, {"kind": "starting"}),
    ],
)
def test_a_running_session_is_alive_with_its_pid_and_activity(
    tmp_path: Path, status: dict[str, str], activity: JsonObject
) -> None:
    register(tmp_path, {7: record(**status)})

    answer = ask(tmp_path, "alive", SESSION, running={7: "100"})

    assert isinstance(answer, Told)
    assert rows(answer) == [{"sessionId": SESSION, "pid": 7, "activity": activity}]


def test_a_session_with_a_socket_is_alive_with_its_address(tmp_path: Path) -> None:
    socket = "/run/user/1000/cc-socks/7.sock"
    register(tmp_path, {7: record(status="idle", messagingSocketPath=socket)})

    answer = ask(tmp_path, "alive", SESSION, running={7: "100"})

    assert [row["address"] for row in rows(answer)] == [f"uds:{socket}"]


def test_a_session_open_in_two_processes_is_alive_in_both(tmp_path: Path) -> None:
    register(tmp_path, {7: record(status="idle"), 8: record(status="busy")})

    answer = ask(tmp_path, "alive", SESSION, running={7: "100", 8: "100"})

    assert pids(answer) == [7, 8]


@pytest.mark.parametrize(
    "running",
    [
        pytest.param({}, id="its file outlived it"),
        pytest.param({7: "200"}, id="another process took its pid"),
    ],
)
def test_a_session_whose_process_ended_is_dead(
    tmp_path: Path, running: dict[int, str]
) -> None:
    register(tmp_path, {7: record(status="busy")})

    assert ask(tmp_path, "alive", SESSION, running=running) == No()


def test_only_the_asked_session_counts_as_alive(tmp_path: Path) -> None:
    register(tmp_path, {7: record(OTHER, status="busy")})
    _ = (tmp_path / "sessions" / "7.0a1b.key").write_text("not a session")

    assert ask(tmp_path, "alive", SESSION, running={7: "100"}) == No()


BROKEN: list[JsonObject | str] = [
    "",
    '{"sessionId": "0000',
    {"sessionId": OTHER, "cwd": "/work"},
    record(OTHER, status="pondering"),
    record(OTHER, status="waiting"),
    record(OTHER, status="idle", messagingSocketPath=""),
    {**record(OTHER, status="idle"), "messagingSocketPath": 7},
    record("no-uuid", status="idle"),
    record(OTHER.replace("-", ""), status="idle"),
]


@pytest.mark.parametrize("broken", BROKEN)
def test_a_broken_file_of_a_running_process_leaves_the_answer_open(
    tmp_path: Path, broken: JsonObject | str
) -> None:
    register(tmp_path, {7: broken})

    answer = ask(tmp_path, "alive", SESSION, running={7: "100"})

    assert isinstance(answer, CannotTell)
    assert (len(answer.doubts), answer.out) == (1, ())


@pytest.mark.parametrize(
    ("recorded", "running"),
    [
        ("", "100"),
        ("100.5", "100"),
        (MACOS_START, "100"),
        ("100", MACOS_START),
        ("Fri Dec  4 2026", MACOS_START),
        ("2026-12-04T12:00:00Z", MACOS_START),
    ],
)
def test_a_start_time_not_as_the_platform_writes_it_leaves_the_answer_open(
    tmp_path: Path, recorded: str, running: str
) -> None:
    register(tmp_path, {7: record(start=recorded, status="idle")})

    answer = ask(tmp_path, "alive", SESSION, running={7: running})

    assert isinstance(answer, CannotTell)


@pytest.mark.parametrize(
    ("running", "answer_type"),
    [(MACOS_START, Told), ("Fri Dec  4 12:00:01 2026", No)],
)
def test_a_macos_start_time_tells_a_live_session_from_a_reused_pid(
    tmp_path: Path, running: str, answer_type: type[Answer]
) -> None:
    register(tmp_path, {7: record(start=MACOS_START, status="idle")})

    answer = ask(tmp_path, "alive", SESSION, running={7: running})

    assert isinstance(answer, answer_type)


@pytest.mark.parametrize("name", ["session.json", "0.json", "7.tmp.json"])
def test_a_registry_file_named_after_no_process_leaves_the_answer_open(
    tmp_path: Path, name: str
) -> None:
    register(tmp_path, {})
    _ = (tmp_path / "sessions" / name).write_text(json.dumps(record()))

    answer = ask(tmp_path, "alive", SESSION, running={7: "100"})

    assert isinstance(answer, CannotTell)
    assert name in answer.doubts[0].reason


def test_a_broken_file_hides_no_live_match(tmp_path: Path) -> None:
    register(tmp_path, {7: "", 8: record(status="idle")})

    answer = ask(tmp_path, "alive", SESSION, running={7: "100", 8: "100"})

    assert isinstance(answer, Told)
    assert (pids(answer), len(answer.doubts)) == ([8], 1)


def test_a_broken_file_of_an_ended_process_is_skipped(tmp_path: Path) -> None:
    register(tmp_path, {7: ""})

    assert ask(tmp_path, "alive", SESSION) == No()
    assert live(ask(tmp_path, "live")) == []


def test_a_start_time_that_cannot_be_read_leaves_the_answer_open(
    tmp_path: Path,
) -> None:
    register(tmp_path, {7: record(status="idle")})

    answer = ask(tmp_path, "alive", SESSION, running={7: Unjudged("denied")})

    assert answer == CannotTell((Unjudged("denied"),))


@pytest.mark.parametrize("session", ["", "abc", "{" + SESSION + "}", OTHER + "\n"])
def test_an_id_not_as_claude_writes_it_is_no_answer(
    tmp_path: Path, session: str
) -> None:
    register(tmp_path, {})

    with pytest.raises(ValueError, match=r"UUID|badly formed"):
        _ = ask(tmp_path, "alive", session)


def test_live_names_the_config_dir_it_read(tmp_path: Path) -> None:
    register(tmp_path, {})

    answer = ask(tmp_path, "live")

    assert isinstance(answer, Told)
    assert rows(answer) == [{"root": str(tmp_path), "sessions": []}]


def test_live_names_a_relative_config_dir_in_full(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    register(tmp_path, {})
    monkeypatch.chdir(tmp_path.parent)

    answer = ask(Path(tmp_path.name), "live")

    assert rows(answer) == [{"root": str(tmp_path), "sessions": []}]


def test_a_session_at_a_dialog_is_live_with_what_it_waits_for(tmp_path: Path) -> None:
    register(tmp_path, {7: record(status="waiting", waitingFor="permission prompt")})
    _ = said(tmp_path, reply(NOON, QUESTION))

    answer = ask(tmp_path, "live", running={7: "100"})

    assert isinstance(answer, Told)
    assert live(answer) == [
        {
            "sessionId": SESSION,
            "cwd": "/work",
            "activity": {"kind": "waiting", "for": "permission prompt"},
        }
    ]


@pytest.mark.parametrize("status", ["idle", "shell"])
def test_a_session_whose_turn_ended_on_a_question_is_live_with_it(
    tmp_path: Path, status: str
) -> None:
    register(tmp_path, {7: record(status=status)})
    _ = said(
        tmp_path,
        prompt(NOON, "ship it"),
        reply(LATER, f"All green.\n\n{QUESTION}\n\nI recommend now."),
    )

    answer = ask(tmp_path, "live", running={7: "100"})

    assert isinstance(answer, Told)
    assert live(answer) == [
        {
            "sessionId": SESSION,
            "cwd": "/work",
            "activity": {"kind": status},
            "question": QUESTION,
        }
    ]


@pytest.mark.parametrize(
    ("status", "after"),
    [
        pytest.param("busy", [], id="its turn still runs"),
        pytest.param("idle", [prompt(LATER, "now")], id="answered, nothing said since"),
        pytest.param(
            "idle", [prompt(LATER, "now"), reply(LATER, "Done.")], id="answered"
        ),
    ],
)
def test_a_session_with_no_open_question_is_live_without_one(
    tmp_path: Path, status: str, after: list[JsonObject]
) -> None:
    register(tmp_path, {7: record(status=status)})
    _ = said(tmp_path, reply(NOON, QUESTION), *after)

    answer = ask(tmp_path, "live", running={7: "100"})

    assert live(answer) == [
        {"sessionId": SESSION, "cwd": "/work", "activity": {"kind": status}}
    ]


def test_a_session_with_no_transcript_yet_is_live_without_a_question(
    tmp_path: Path,
) -> None:
    register(tmp_path, {7: record(status="idle")})

    answer = ask(tmp_path, "live", running={7: "100"})

    assert isinstance(answer, Told)
    assert ["question" in one for one in live(answer)] == [False]


def test_a_named_session_is_live_with_its_title(tmp_path: Path) -> None:
    register(tmp_path, {7: record(status="busy", name="Fix\tthe watch")})

    answer = ask(tmp_path, "live", running={7: "100"})

    assert [one["title"] for one in live(answer)] == ["Fix\tthe watch"]


@pytest.mark.parametrize("name", ["", "  ", None, 7, {"text": "Fix"}])
def test_a_name_that_is_no_text_leaves_a_live_session_without_title(
    tmp_path: Path, name: Json
) -> None:
    register(tmp_path, {7: {**record(status="busy"), "name": name}})

    answer = ask(tmp_path, "live", running={7: "100"})

    assert isinstance(answer, Told)
    assert ["title" in one for one in live(answer)] == [False]


@pytest.mark.parametrize(
    "status", [{"status": "idle"}, {"status": "waiting", "waitingFor": "dialog open"}]
)
def test_a_session_is_live_with_the_time_its_status_began(
    tmp_path: Path, status: dict[str, str]
) -> None:
    register(tmp_path, {7: {**record(**status), **STATUS_SINCE}})

    answer = ask(tmp_path, "live", running={7: "100"})

    assert [one["since"] for one in live(answer)] == [SINCE]


@pytest.mark.parametrize("recorded", [None, "noon", 10**30, [1796385600250]])
def test_a_status_time_of_an_unknown_shape_leaves_a_live_session_without_since(
    tmp_path: Path, recorded: Json
) -> None:
    register(tmp_path, {7: {**record(status="idle"), "statusUpdatedAt": recorded}})

    answer = ask(tmp_path, "live", running={7: "100"})

    assert isinstance(answer, Told)
    assert ["since" in one for one in live(answer)] == [False]


def test_live_lists_what_it_can_beside_what_it_cannot_tell(tmp_path: Path) -> None:
    dialog = record(OTHER, status="waiting", waitingFor="dialog open")
    register(tmp_path, {7: "", 8: record(status="idle"), 9: dialog})
    unopenable_transcript(tmp_path)

    answer = ask(tmp_path, "live", running={7: "100", 8: "100", 9: "100"})

    assert isinstance(answer, CannotTell)
    assert len(answer.doubts) == 2
    assert [one["sessionId"] for one in live(answer)] == [OTHER]


def test_last_text_is_the_newest_text_whatever_tools_ran_after(tmp_path: Path) -> None:
    _ = said(
        tmp_path,
        reply(NOON, "Old."),
        reply(LATER, "New.\nTwo lines."),
        *model_call("m1", 1_000, bash("toolu_01", "ls")),
        tool_result("toolu_01"),
    )

    assert ask(tmp_path, "last-text", SESSION) == Told(("New.\nTwo lines.",))


def test_last_text_reads_the_newer_of_two_transcripts(tmp_path: Path) -> None:
    os.utime(said(tmp_path, reply(NOON, "Moved away.")), (1, 1))
    moved = tmp_path / "projects" / "-moved" / f"{SESSION}.jsonl"
    write_transcript(moved, [reply(NOON, "Moved here.")])
    os.utime(moved, (2, 2))

    assert ask(tmp_path, "last-text", SESSION) == Told(("Moved here.",))


def test_a_session_that_said_nothing_has_no_last_text(tmp_path: Path) -> None:
    _ = said(tmp_path, prompt(NOON, "hello"))

    assert ask(tmp_path, "last-text", SESSION) == No()
    assert ask(tmp_path, "last-text", OTHER) == No()


def test_a_transcript_that_cannot_be_opened_is_not_one_without_text(
    tmp_path: Path,
) -> None:
    unopenable_transcript(tmp_path)

    assert isinstance(ask(tmp_path, "last-text", SESSION), CannotTell)


def only_the_tail(*newest_first: JsonObject) -> Iterator[bytes]:
    """A transcript's newest lines, then a failure for whoever reads on."""
    for line in newest_first:
        yield json.dumps(line).encode()
    pytest.fail("read past the tail")


def test_the_last_text_is_found_without_reading_older_lines() -> None:
    lines = only_the_tail(tool_result("toolu_01"), reply(NOON, "Done."))

    assert newest_text(lines) == "Done."


def test_an_open_question_is_found_without_reading_older_lines() -> None:
    assert open_question(only_the_tail(reply(NOON, QUESTION))) == Question(QUESTION)


def test_a_turn_with_no_text_is_read_no_further_than_its_prompt() -> None:
    lines = only_the_tail(tool_result("toolu_01"), prompt(NOON, "ship it"))

    assert open_question(lines) is None


@pytest.mark.parametrize("closing", ["", "**", "_", "`", "** ", "`**"])
def test_a_question_mark_closed_by_markdown_still_asks(closing: str) -> None:
    line = "Which one?" + closing

    assert open_question([json.dumps(reply(NOON, line)).encode()]) == Question(
        line.strip()
    )


def stat_line(name: bytes, state: bytes) -> bytes:
    """A line of /proc/<pid>/stat whose field n holds n, from the fourth on."""
    return b"7 (%s) %s %s\n" % (name, state, b" ".join(b"%d" % n for n in range(4, 53)))


def test_a_start_time_is_read_past_any_process_name() -> None:
    assert parse_stat(stat_line(b"a) Z (\xff b", b"S")) == "22"


@pytest.mark.parametrize("state", [b"Z", b"X"])
def test_a_zombie_runs_no_more(state: bytes) -> None:
    assert parse_stat(stat_line(b"claude", state)) is None


def test_a_stat_line_cut_short_is_no_start_time() -> None:
    assert isinstance(parse_stat(b"7 (claude) S 1 7"), Unjudged)


STARTS = st.sampled_from(["100", "200", "300"])


@given(recorded=STARTS, running=st.dictionaries(st.sampled_from([7, 8]), STARTS))
def test_a_session_is_alive_iff_its_pid_runs_with_the_recorded_start(
    recorded: str, running: dict[int, str]
) -> None:
    with TemporaryDirectory() as config:
        register(Path(config), {7: record(start=recorded, status="idle")})

        answer = ask(Path(config), "alive", SESSION, running=running)

    assert isinstance(answer, Told) == ((7, recorded) in running.items())


# What a pid's registry file may hold, by the session it names.
FILES: dict[str, JsonObject | str] = {
    SESSION: record(status="busy"),
    OTHER: record(OTHER, status="busy"),
    "broken": "",
}


@given(
    files=st.dictionaries(st.integers(1, 9), st.sampled_from(sorted(FILES))),
    running=st.sets(st.integers(1, 9)),
)
def test_live_lists_each_running_process_and_is_sure_iff_it_judged_all(
    files: dict[int, str], running: set[int]
) -> None:
    with TemporaryDirectory() as config:
        register(Path(config), {pid: FILES[name] for pid, name in files.items()})

        answer = ask(Path(config), "live", running=dict.fromkeys(running, "100"))

    found = [files[pid] for pid in sorted(files) if pid in running]
    assert [one["sessionId"] for one in live(answer)] == [
        name for name in found if name != "broken"
    ]
    assert isinstance(answer, CannotTell) == ("broken" in found)


# Lone surrogates too, which st.characters leaves out unless they are named.
@given(
    text=st.text(st.characters() | st.characters(categories=["Cs"]), max_size=20),
)
def test_live_prints_any_title_and_question_as_strict_json_on_one_line(
    text: str,
) -> None:
    with TemporaryDirectory() as config:
        register(Path(config), {7: record(status="idle", name=f"a {text}")})
        _ = said(Path(config), reply(NOON, f"{text}?"))

        answer = ask(Path(config), "live", running={7: "100"})

    [session] = live(answer)
    assert not isinstance(answer, No)
    [line] = answer.out
    assert line.isprintable()
    # A lone surrogate fails to encode.
    assert str(session["title"]).encode()
    assert str(session["question"]).encode()


@given(milliseconds=st.integers(0, 4_102_444_800_000))
def test_live_prints_since_as_the_very_moment_claude_recorded(
    milliseconds: int,
) -> None:
    with TemporaryDirectory() as config:
        told = {**record(status="idle"), "statusUpdatedAt": milliseconds}
        register(Path(config), {7: told})

        answer = ask(Path(config), "live", running={7: "100"})

    [session] = live(answer)
    since = datetime.fromisoformat(str(session["since"]))
    assert (since - EPOCH) / timedelta(milliseconds=1) == milliseconds


def built(config: Path, *argv: str) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run(
        [os.environ["CLAUDE_SESSIONS"], *argv],
        env={"CLAUDE_CONFIG_DIR": str(config)},
        capture_output=True,
        check=False,
    )


def test_the_built_program_answers_for_a_real_process(tmp_path: Path) -> None:
    pid = os.getpid()
    start = started(Pid(pid))
    assert isinstance(start, str)
    register(tmp_path, {pid: record(start=start, status="busy")})
    _ = said(tmp_path, reply(NOON, "half an emoji \ud83d"))

    alive = built(tmp_path, "alive", SESSION)
    text = built(tmp_path, "last-text", SESSION)

    assert (alive.returncode, json.loads(alive.stdout)["pid"]) == (0, pid)
    assert (text.returncode, text.stdout) == (0, b"half an emoji ?\n")
    assert built(tmp_path, "alive", OTHER).returncode == 1


def test_the_built_program_answers_alive_as_the_kernel_reads_it(tmp_path: Path) -> None:
    pid = os.getpid()
    start = started(Pid(pid))
    assert isinstance(start, str)
    idle = record(start=start, status="idle")
    files: dict[str, dict[int, JsonObject | str]] = {
        "idle": {pid: idle},
        "busy": {pid: record(start=start, status="busy")},
        "at a dialog": {
            pid: record(start=start, status="waiting", waitingFor="input needed")
        },
        "dead": {pid: record(OTHER, start=start, status="busy")},
        "cannot tell": {pid: ""},
        # The parent is a process that surely runs too.
        "idle, and in a process it cannot read": {pid: idle, os.getppid(): ""},
        "idle, and has an address": {
            pid: {**idle, "messagingSocketPath": "/run/s.sock"}
        },
    }
    answers: dict[str, object] = {}
    for name, registry in files.items():
        config = tmp_path / name
        config.mkdir()
        register(config, registry)
        answer = built(config, "alive", SESSION)
        out = answer.stdout.decode().replace(f'"pid": {pid}', '"pid": 7')
        answers[name] = {
            "exit": answer.returncode,
            "out": out.splitlines(),
            "doubt": answer.stderr != b"",
        }

    assert answers == json.loads((KERNEL_READS / "sessions-alive.json").read_text())


def test_the_built_program_answers_live_as_the_kernel_reads_it(tmp_path: Path) -> None:
    pid = os.getpid()
    start = started(Pid(pid))
    assert isinstance(start, str)
    busy = record(start=start, status="busy")
    files: dict[str, dict[int, JsonObject | str]] = {
        "none runs": {},
        "busy": {pid: busy},
        "idle": {pid: {**record(start=start, status="idle"), **STATUS_SINCE}},
        "at a dialog": {
            pid: record(start=start, status="waiting", waitingFor="input needed")
        },
        "asks, and has a title": {
            pid: record(start=start, status="idle", name="\u0416\twatch")
        },
        # The parent is a process that surely runs too.
        "cannot tell of one": {pid: busy, os.getppid(): ""},
    }
    answers: dict[str, object] = {}
    for name, registry in files.items():
        config = tmp_path / name
        config.mkdir()
        register(config, registry)
        if name.startswith("asks"):
            _ = said(config, reply(NOON, QUESTION))
        answer = built(config, "live")
        out = answer.stdout.decode().replace(str(config), "/config")
        answers[name] = {
            "exit": answer.returncode,
            "out": out.splitlines(),
            "doubt": answer.stderr != b"",
        }

    assert answers == json.loads((KERNEL_READS / "sessions-live.json").read_text())


def test_the_built_program_exits_2_with_the_reason_when_it_cannot_tell(
    tmp_path: Path,
) -> None:
    unopenable_transcript(tmp_path)

    text = built(tmp_path, "last-text", SESSION)

    assert (text.returncode, text.stdout) == (2, b"")
    assert SESSION.encode() in text.stderr


def test_the_built_program_never_calls_its_own_failure_dead(tmp_path: Path) -> None:
    no_registry = built(tmp_path, "alive", SESSION)

    assert no_registry.returncode == 2
    assert b"sessions" in no_registry.stderr
    assert built(tmp_path, "alive").returncode == 2
