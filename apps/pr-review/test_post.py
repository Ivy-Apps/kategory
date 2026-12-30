"""post.py's provider table and redaction, in process; then a review run of
the real kernel driven through OpenCode's envelopes against the fake gh."""

import json
import os
import re
import shlex
import sqlite3
import subprocess
import tempfile
from collections.abc import Generator, Iterable, Iterator
from contextlib import closing, contextmanager
from dataclasses import dataclass
from datetime import datetime
from itertools import combinations
from pathlib import Path
from typing import cast

import pytest
from agent_hook import JsonObject
from hypothesis import given, settings
from hypothesis import strategies as st
from plugin_envelopes import LEAD, after, answer, before, handed_back, spawned
from post import UsageError, main, provider_key, redact, secrets

# The provider table


@pytest.mark.parametrize(
    ("model", "key"),
    [
        ("deepseek/deepseek-v4-pro", "DEEPSEEK_API_KEY"),
        ("anthropic/claude-sonnet", "ANTHROPIC_API_KEY"),
        ("openai/gpt-5", "OPENAI_API_KEY"),
        ("openrouter/anthropic/claude-sonnet", "OPENROUTER_API_KEY"),
    ],
)
def test_each_provider_reads_its_key_variable(model: str, key: str) -> None:
    assert provider_key(model, model) == key


def test_models_of_one_provider_share_its_key() -> None:
    assert (
        provider_key("deepseek/deepseek-v4-pro", "deepseek/deepseek-flash")
        == "DEEPSEEK_API_KEY"
    )


@pytest.mark.parametrize(
    ("lead", "worker", "error"),
    [
        ("mistral/large", "mistral/large", "unknown provider 'mistral'"),
        ("deepseek/deepseek-v4-pro", "openai/gpt-5", "differs"),
        ("deepseek", "deepseek", "is not provider/model"),
        ("/x", "/x", "is not provider/model"),
    ],
)
def test_an_unknown_provider_or_a_mismatch_exits_2(
    capsys: pytest.CaptureFixture[str], lead: str, worker: str, error: str
) -> None:
    assert main(["provider-env", "--lead", lead, "--worker", worker]) == 2
    captured = capsys.readouterr()
    assert captured.out == ""
    assert error in captured.err


def test_provider_env_prints_only_the_variable(
    capsys: pytest.CaptureFixture[str],
) -> None:
    assert main(["provider-env", "--lead", "openai/a", "--worker", "openai/b"]) == 0
    assert capsys.readouterr().out == "OPENAI_API_KEY\n"


# Redaction

KEY = "sk-live-0123456789abcdef"


def test_redact_blanks_a_value_in_a_text_file_with_as_many_stars(
    tmp_path: Path,
) -> None:
    source = tmp_path / "review.md"
    _ = source.write_text(f"the key {KEY} twice: {KEY}\n")

    leaked = redact([source], [KEY], tmp_path / "out")

    assert leaked == []
    assert (
        tmp_path / "out" / "review.md"
    ).read_text() == f"the key {'*' * len(KEY)} twice: {'*' * len(KEY)}\n"
    assert KEY in source.read_text()


def test_redact_copies_a_directory_whole_under_its_name(tmp_path: Path) -> None:
    notes = tmp_path / "review-o-r-1-abc" / ""
    (notes / "sub").mkdir(parents=True)
    _ = (notes / "plan.md").write_text("plain")
    _ = (notes / "sub" / "deep.md").write_text(KEY)

    leaked = redact([notes], [KEY], tmp_path / "out")

    assert leaked == []
    assert (tmp_path / "out" / "review-o-r-1-abc" / "plan.md").read_text() == "plain"
    assert (
        tmp_path / "out" / "review-o-r-1-abc" / "sub" / "deep.md"
    ).read_text() == "*" * len(KEY)


def test_redact_drops_every_link_and_never_reads_through_one(tmp_path: Path) -> None:
    outside = tmp_path / "outside"
    (outside / "dir").mkdir(parents=True)
    _ = (outside / "file.md").write_text("unlisted")
    notes = tmp_path / "notes"
    notes.mkdir()
    _ = (notes / "plan.md").write_text("plain")
    (notes / "file-link").symlink_to(outside / "file.md")
    (notes / "dir-link").symlink_to(outside / "dir")
    (notes / "dangling").symlink_to(tmp_path / "gone")
    (tmp_path / "top-link").symlink_to(outside / "file.md")

    leaked = redact([notes, tmp_path / "top-link"], [KEY], tmp_path / "out")

    assert leaked == []
    assert sorted(
        str(path.relative_to(tmp_path / "out"))
        for path in (tmp_path / "out").rglob("*")
    ) == ["notes", "notes/plan.md"]


@contextmanager
def live_wal(path: Path) -> Generator[sqlite3.Connection]:
    """A database while its writer still runs: every row stays in the -wal file."""
    with closing(sqlite3.connect(path, isolation_level=None)) as db:
        _ = db.execute("PRAGMA journal_mode=WAL")
        _ = db.execute("PRAGMA wal_autocheckpoint=0")
        # No fsync: a test store need not survive a crash.
        _ = db.execute("PRAGMA synchronous=OFF")
        yield db


@contextmanager
def live_store(path: Path, rows: Iterable[str]) -> Generator[None]:
    """A live store like the kernel's, cut down to one append-only table."""
    with live_wal(path) as db:
        _ = db.execute(
            "CREATE TABLE events (seq INTEGER PRIMARY KEY, payload TEXT NOT NULL) STRICT"
        )
        _ = db.execute(
            "CREATE TRIGGER events_no_update BEFORE UPDATE ON events BEGIN SELECT RAISE(ABORT, 'events is append-only'); END"
        )
        for row in rows:
            _ = db.execute("INSERT INTO events (payload) VALUES (?)", (row,))
        yield


def payloads(path: Path) -> list[str]:
    with closing(sqlite3.connect(path)) as db:
        rows: list[tuple[str]] = db.execute(
            "SELECT payload FROM events ORDER BY seq"
        ).fetchall()
    return [payload for (payload,) in rows]


def test_redact_blanks_a_value_in_a_live_wal_store_and_keeps_it_append_only(
    tmp_path: Path,
) -> None:
    store = tmp_path / "kernel-v2.db"
    with live_store(store, [f'{{"token": "{KEY}"}}', "clean"]):
        assert KEY.encode() not in store.read_bytes()

        leaked = redact([store], [KEY], tmp_path / "out")

    copy = tmp_path / "out" / "kernel-v2.db"
    assert leaked == []
    assert payloads(copy) == [f'{{"token": "{"*" * len(KEY)}"}}', "clean"]
    assert sorted(path.name for path in (tmp_path / "out").iterdir()) == [
        "kernel-v2.db"
    ]
    with closing(sqlite3.connect(copy)) as db, pytest.raises(sqlite3.IntegrityError):
        _ = db.execute("UPDATE events SET payload = 'x'")


def test_a_copy_still_holding_a_value_is_deleted_and_fails_the_run(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
) -> None:
    store = tmp_path / "kernel-v2.db"
    with closing(sqlite3.connect(store)) as db:
        _ = db.execute("CREATE TABLE blobs (data BLOB)")
        _ = db.execute("INSERT INTO blobs VALUES (?)", (KEY.encode(),))
        db.commit()
    _ = (tmp_path / "review.md").write_text(KEY)
    monkeypatch.setenv("API_KEY", KEY)
    out = tmp_path / "out"

    code = main(
        [
            "redact",
            "--env",
            "API_KEY",
            "--out",
            str(out),
            str(store),
            str(tmp_path / "review.md"),
        ]
    )

    assert code == 1
    assert sorted(path.name for path in out.iterdir()) == ["review.md"]
    assert KEY not in capsys.readouterr().err


def store_with_key_across_a_page(path: Path) -> None:
    """A store whose one blob holds KEY split across two overflow pages, so
    the file's raw bytes never hold it whole."""
    # KEY crosses a page edge at len(KEY) - 1 offsets in a row, so a step of
    # that many skips no edge.
    for offset in range(4000, 8200, len(KEY) - 1):
        path.unlink(missing_ok=True)
        data = bytearray(b"x" * 12000)
        data[offset : offset + len(KEY)] = KEY.encode()
        with closing(sqlite3.connect(path)) as db:
            _ = db.execute("CREATE TABLE blobs (data BLOB)")
            _ = db.execute("INSERT INTO blobs VALUES (?)", (bytes(data),))
            db.commit()
        if KEY.encode() not in path.read_bytes():
            return
    raise AssertionError("no offset splits KEY across a page")


def test_a_store_with_a_value_split_across_blob_pages_is_deleted(
    tmp_path: Path,
) -> None:
    store = tmp_path / "kernel-v2.db"
    store_with_key_across_a_page(store)

    leaked = redact([store], [KEY], tmp_path / "out")

    assert leaked == [tmp_path / "out" / "kernel-v2.db"]
    assert list((tmp_path / "out").iterdir()) == []


def test_redact_reaches_tables_and_columns_whose_names_hold_a_quote(
    tmp_path: Path,
) -> None:
    store = tmp_path / "odd.db"
    with closing(sqlite3.connect(store)) as db:
        _ = db.execute('CREATE TABLE "say ""hi""" ("the ""key""" TEXT)')
        _ = db.execute('INSERT INTO "say ""hi""" VALUES (?)', (KEY,))
        db.commit()

    leaked = redact([store], [KEY], tmp_path / "out")

    assert leaked == []
    with closing(sqlite3.connect(tmp_path / "out" / "odd.db")) as db:
        assert db.execute('SELECT * FROM "say ""hi"""').fetchall() == [
            ("*" * len(KEY),)
        ]


# Denied calls

HERE = Path(__file__).parent
# The kernel's own golden of its schema. mutation-diff copies it beside this file.
SCHEMA = next(
    path
    for path in (
        HERE / "schema-open.sql",
        HERE.parents[1] / "kernel" / "golden" / "schema-open.sql",
    )
    if path.exists()
).read_text()

# Over one 4 KB page. The word repeats, so a page edge cannot hide every copy.
COMMAND = "curl --data " + "zebracommand " * 700
REASON = "quaggareason " * 3
GUARD: JsonObject = {"kind": "guard", "hook": "wait-guard"}


@contextmanager
def kernel_store(
    path: Path, events: Iterable[tuple[str, JsonObject]]
) -> Generator[None]:
    """A live store on the kernel's schema with one run and these events, each
    a type and its data."""
    with live_wal(path) as db:
        _ = db.executescript(f"BEGIN; {SCHEMA} COMMIT;")
        _ = db.execute(
            "INSERT INTO runs (id, flow, notes_dir, created_at) VALUES ('r1', 'engineer', '/notes', '2026-01-01T00:00:00.000Z')"
        )
        for seq, (kind, data) in enumerate(events, start=1):
            _ = db.execute(
                "INSERT INTO events (run_id, seq, schema_version, type, time, data) VALUES ('r1', ?, 1, ?, '2026-01-01T00:00:00.000Z', ?)",
                (seq, kind, json.dumps(data)),
            )
        yield


def event_data(path: Path) -> list[JsonObject]:
    with closing(sqlite3.connect(path)) as db:
        rows: list[tuple[str]] = db.execute(
            "SELECT data FROM events ORDER BY position"
        ).fetchall()
    return [cast("JsonObject", json.loads(data)) for (data,) in rows]


def test_redact_blanks_a_denied_calls_command_and_reason_in_the_copy_only(
    tmp_path: Path,
) -> None:
    store = tmp_path / "kernel-v2.db"
    denials: list[tuple[str, JsonObject]] = [
        (
            "tool_denied",
            {
                "agent": "a1",
                "denied": {"kind": "shell", "command": COMMAND},
                "denier": GUARD,
                "denial_reason": REASON,
            },
        ),
        (
            "tool_denied",
            {
                "denied": {"kind": "other", "tool_name": "WebFetch"},
                "denier": GUARD,
                "denial_reason": REASON,
            },
        ),
        ("another_type", {"denial_reason": "kept"}),
    ]
    with kernel_store(store, denials):
        leaked = redact([store], [KEY], tmp_path / "out")

        assert event_data(store) == [data for _, data in denials]

    copy = tmp_path / "out" / "kernel-v2.db"
    assert leaked == []
    assert event_data(copy) == [
        {
            "agent": "a1",
            "denied": {"kind": "shell", "command": "REDACTED"},
            "denier": GUARD,
            "denial_reason": "REDACTED",
        },
        {
            "denied": {"kind": "other", "tool_name": "WebFetch"},
            "denier": GUARD,
            "denial_reason": "REDACTED",
        },
        {"denial_reason": "kept"},
    ]
    with closing(sqlite3.connect(copy)) as db:
        cells = "\n".join(db.iterdump())
    for text in ("zebracommand", "quaggareason"):
        assert text not in cells
        assert text.encode() not in copy.read_bytes()


@pytest.mark.parametrize(
    "data",
    [
        pytest.param(
            {"denied": {"kind": "shell", "cmd": COMMAND}, "denial_reason": REASON},
            id="command",
        ),
        pytest.param(
            {"denied": {"kind": "shell", "command": COMMAND}, "reason": REASON},
            id="reason",
        ),
    ],
)
def test_redact_fails_on_a_denied_call_whose_text_is_under_another_key(
    tmp_path: Path, data: JsonObject
) -> None:
    store = tmp_path / "kernel-v2.db"

    with (
        kernel_store(store, [("tool_denied", data)]),
        pytest.raises(RuntimeError, match="denied call"),
    ):
        _ = redact([store], [KEY], tmp_path / "out")


def test_secrets_skip_an_empty_value_and_put_the_longest_first() -> None:
    environ = {"API_KEY": "short", "GH_TOKEN": "a-longer-one", "EMPTY": ""}

    assert secrets(["API_KEY", "GH_TOKEN", "EMPTY"], environ) == (
        "a-longer-one",
        "short",
    )


def test_secrets_refuse_an_unset_name() -> None:
    with pytest.raises(UsageError):
        _ = secrets(["API_KEY"], {})


# Properties

key_like = st.text(
    alphabet="abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-",
    min_size=8,
    max_size=64,
)


@given(key_like, st.lists(st.text(max_size=50), min_size=1, max_size=5))
def test_a_redacted_text_file_never_holds_the_secret(
    secret: str, parts: list[str]
) -> None:
    with tempfile.TemporaryDirectory() as tmp:
        source = Path(tmp) / "notes.md"
        _ = source.write_text(secret.join(parts))

        leaked = redact([source], [secret], Path(tmp) / "out")

        assert leaked == []
        assert secret.encode() not in (Path(tmp) / "out" / "notes.md").read_bytes()


@given(
    key_like,
    st.lists(
        st.tuples(st.text(max_size=30), st.text(max_size=30)), min_size=1, max_size=5
    ),
)
def test_a_redacted_store_never_holds_the_secret(
    secret: str, rows: list[tuple[str, str]]
) -> None:
    with tempfile.TemporaryDirectory() as tmp:
        store = Path(tmp) / "kernel-v2.db"
        with live_store(store, [before + secret + after for before, after in rows]):
            leaked = redact([store], [secret], Path(tmp) / "out")

        copy = Path(tmp) / "out" / "kernel-v2.db"
        assert leaked == []
        assert secret.encode() not in copy.read_bytes()
        assert len(payloads(copy)) == len(rows)


# Each example builds and vacuums the kernel's whole schema.
@settings(max_examples=25)
@given(st.lists(st.tuples(st.text(), st.text()), min_size=1, max_size=5))
def test_a_redacted_store_keeps_every_denied_call_without_its_texts(
    denials: list[tuple[str, str]],
) -> None:
    with tempfile.TemporaryDirectory() as tmp:
        store = Path(tmp) / "kernel-v2.db"
        events: list[tuple[str, JsonObject]] = [
            (
                "tool_denied",
                {
                    "denied": {"kind": "shell", "command": command},
                    "denial_reason": reason,
                },
            )
            for command, reason in denials
        ]
        with kernel_store(store, events):
            leaked = redact([store], [KEY], Path(tmp) / "out")

        assert leaked == []
        assert event_data(Path(tmp) / "out" / "kernel-v2.db") == [
            {
                "denied": {"kind": "shell", "command": "REDACTED"},
                "denial_reason": "REDACTED",
            }
        ] * len(denials)


# End to end: the fake gh on PATH

FAKE_GH = os.environ.get("FAKE_GH")
needs_fake_gh = pytest.mark.skipif(
    FAKE_GH is None,
    reason="python-tests sets FAKE_GH to the packaged fake gh; mutation-diff runs the in-process tests only",
)


@pytest.fixture
def github(tmp_path: Path) -> Iterator[dict[str, str]]:
    """The env of a review of PR #1 on the fake GitHub: `feat`
    changes three files of `main`, both pushed to its origin, as gh.bats sets
    it up. The repo is `tmp_path / "repo"`, on `feat`."""
    assert FAKE_GH is not None
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    (bin_dir / "gh").symlink_to(FAKE_GH)
    state = tmp_path / "gh"
    state.mkdir()
    repo = tmp_path / "repo"
    origin = tmp_path / "origin.git"
    env = {
        **os.environ,
        "PATH": f"{bin_dir}{os.pathsep}{os.environ['PATH']}",
        "HARNESS_DRY_RUN_GH_STATE": str(state),
        "GH_REPO": "o/r",
        "GIT_AUTHOR_NAME": "t",
        "GIT_AUTHOR_EMAIL": "t@example.invalid",
        "GIT_COMMITTER_NAME": "t",
        "GIT_COMMITTER_EMAIL": "t@example.invalid",
    }

    def git(*args: str) -> None:
        _ = subprocess.run(["git", "-C", str(repo), *args], env=env, check=True)

    _ = subprocess.run(["git", "init", "-q", "--bare", str(origin)], check=True)
    _ = subprocess.run(["git", "init", "-q", "-b", "main", str(repo)], check=True)
    git("remote", "add", "origin", str(origin))
    # Three files, so a review run of the PR has a file for each of two
    # shards and one for its seams slot.
    write_files(repo, BASE_FILES)
    git("add", "-A")
    git("commit", "-q", "-m", "base")
    git("push", "-q", "origin", "main")
    git("checkout", "-q", "-b", "feat")
    write_files(repo, {path: text.upper() for path, text in BASE_FILES.items()})
    git("commit", "-q", "-a", "-m", "change")
    git("push", "-q", "origin", "feat")
    _ = subprocess.run(
        ["gh", "pr", "create", "--title", "t", "--body", "b"],
        cwd=repo,
        env=env,
        check=True,
        capture_output=True,
    )
    yield env


BASE_FILES = {"src/a.py": "a = 1\nb = 2\n", "src/b.py": "b = 1\n", "README.md": "hi\n"}


def write_files(repo: Path, files: dict[str, str]) -> None:
    for path, text in files.items():
        (repo / path).parent.mkdir(parents=True, exist_ok=True)
        _ = (repo / path).write_text(text)


# A whole review run: the review flow driven as the pipeline's
# OpenCode drives it, the plugin's envelopes through the built adapter into the
# real kernel, offline against the fake gh. Its laws have their own unit and
# property tests in the kernel; this holds the pieces together.

PR_URL = "https://github.com/o/r/pull/1"
# Each shard the review plan adds, by the one file it assigns.
SHARDS = {"sa": "src/a.py", "sb": "src/b.py", "seams": "README.md"}
# What review_plan.done plants for them: the code tier locks house-rules and
# blockers, at balanced Fuel: blockers on each shard, house-rules on sb and sa
# as a pair, its slot on sb, the first in the plan's order; R1's group G1
# reviews seams alone.
SLOTS = {
    "house-rules@sb",
    "blockers@sa",
    "blockers@sb",
    "house-rules@seams",
    "blockers@seams",
    "G1@seams",
}
# blockers@sa's one finding, by the id triage's `state next` lists it under.
FINDING = "1.blockers.1"
SPAWN = re.compile(r"^SPAWN (\S+) --reviewer (\S+) ", re.MULTILINE)


@dataclass(frozen=True)
class ReviewRun:
    env: dict[str, str]
    # The reviewers the first `state next` of review_group told the lead to
    # spawn, slot to role.
    batch: dict[str, str]


@pytest.fixture
def review_run(
    github: dict[str, str], tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> ReviewRun:
    """A finished review run of PR #1, with two file shards and seams, one
    finding kept. The lead's loop is `state next`, then its record;
    the hooks record each spawn and hand-back, in OpenCode's order."""
    repo = tmp_path / "repo"
    env = github | {
        # Where the pipeline's wrapper keeps the run store.
        "XDG_STATE_HOME": str(tmp_path / "xdg"),
        "CTX_STORE": str(tmp_path / "ctx"),
        # The plugin names the lead's session to every shell (kategory.js).
        "STATE_SESSION": LEAD,
    }
    # The adapter runs in this process's env, as the plugin's hooks run in
    # OpenCode's. The state wrapper appends gh, git and ctx to PATH, so the
    # fake gh before them wins; an older ctx earlier on a local PATH would break
    # gather, and python-tests' PATH has none.
    for name, value in env.items():
        monkeypatch.setenv(name, value)

    def state(*args: str) -> str:
        done = subprocess.run(
            [os.environ["STATE"], *args],
            cwd=repo,
            env=env,
            capture_output=True,
            encoding="utf-8",
            check=False,
        )
        assert done.returncode == 0, f"state {shlex.join(args)}: {done.stderr}"
        return done.stdout

    def step(*outcome: str) -> None:
        _ = state("next")
        _ = state("record", *outcome)

    init = ["init", "--notes", str(tmp_path / "notes"), "--flow", "review"]
    init += ["--pr", PR_URL]
    started = state(*init)
    # The lead's shell call that ran it binds the lead to its run.
    command: JsonObject = {"command": shlex.join(["state", *init])}
    _ = answer(after("shell", command, started, directory=repo))
    step("fuel.set", "balanced")
    # A strict run plans on research: the risk loop's skeptic hands back READY with facts.
    step("risk.research")
    research(repo, "skeptic")
    step("risk.enough")
    step("risk/notes.done")
    _ = state("requirement", "add", "--source", "pr_body", "a is 2")
    for shard, path in SHARDS.items():
        add = ["shard", "add", shard, "--title", shard, "--why", shard]
        _ = state(*add, "--assign", path)
    step("review_plan.done", "code", "R1")
    spawns = cast("list[tuple[str, str]]", SPAWN.findall(state("next")))
    batch = {slot: role for role, slot in spawns}
    review(repo, batch)
    step(
        "triage.done",
        "--decide",
        f"{FINDING}=kept:major:bug:confirmed",
        "--verdict",
        "R1=met",
    )
    step("handback.done", "--assessment", "a changed its value")
    return ReviewRun(env, batch)


def research(repo: Path, role: str) -> None:
    """The risk loop's agent of `role` spawned by its subagent call, then
    handing back READY with facts after its line 1."""
    args: JsonObject = {
        "description": role,
        "prompt": "Fuel: Balanced\nResearch the diff.",
        "agent": role,
    }
    _ = answer(before("subagent", args, directory=repo, call=f"call_{role}"))
    _ = answer(spawned(args, f"ses_{role}", f"call_{role}", repo))
    _ = answer(handed_back("READY\nThe facts.\n", f"ses_{role}", role, repo))


def review(repo: Path, batch: dict[str, str]) -> None:
    """Spawn every reviewer of `batch` at once, as parallel subagent calls,
    each binding its child as it starts, then take each one's hand-back."""
    calls = {slot: reviewer_call(slot, role) for slot, role in batch.items()}
    for slot, args in calls.items():
        call = f"call_{slot}"
        _ = answer(before("subagent", args, directory=repo, call=call))
        _ = answer(spawned(args, f"ses_{slot}", call, repo))
    for slot, role in batch.items():
        _ = answer(handed_back(handback(slot), f"ses_{slot}", role, repo))


def reviewer_call(slot: str, role: str) -> JsonObject:
    """A reviewer's subagent call: its brief's `Reviewer:` line names its slot."""
    return {
        "description": slot,
        "prompt": f"Fuel: Balanced\nReviewer: {slot}\nReview the diff.",
        "agent": role,
    }


def handback(slot: str) -> str:
    """A reviewer's hand-back in the bar's shape: it covers the files of the
    shards it reads, its own and, for the paired house-rules@sb, sa's too;
    blockers@sa finds one problem there, G1 settles R1."""
    path = SHARDS[slot.split("@")[1]]
    covered = [path, SHARDS["sa"]] if slot == "house-rules@sb" else [path]
    found = (
        f"F1 {path}:1 Major a changed its value\n   callers read 1\n   Fix: keep 1"
        if slot == "blockers@sa"
        else "none"
    )
    settled = "\n## Requirements\nR1 Met a is 2" if slot.startswith("G") else ""
    coverage = "\n".join(covered)
    return f"READY\n## Coverage\n{coverage}\n## Findings\n{found}{settled}"


@needs_fake_gh
def test_a_review_run_spawns_every_reviewer_together_seams_included(
    review_run: ReviewRun,
) -> None:
    spans = reviewer_spans(Path(review_run.env["XDG_STATE_HOME"]))

    assert set(review_run.batch) == SLOTS
    assert set(spans) == SLOTS
    ended = {slot: end for slot, (_, end) in spans.items() if end is not None}
    assert set(ended) == set(spans)
    for a, b in combinations(sorted(SLOTS), 2):
        assert spans[a][0] < ended[b] and spans[b][0] < ended[a], (a, b)


def reviewer_spans(
    state_home: Path,
) -> dict[str, tuple[datetime, datetime | None]]:
    """Each reviewer's span in the run store, by the slot its brief names:
    when it started, and when it ended if it did. The gather's researchers
    are no reviewer."""
    store = state_home / "state" / "kernel-v2.db"
    with closing(sqlite3.connect(store)) as db:
        rows = cast(
            "list[tuple[str, str, str | None]]",
            db.execute(
                "SELECT brief, started_at, ended_at FROM spans WHERE agent_role NOT IN ('researcher', 'skeptic')"
            ).fetchall(),
        )
    return {
        slot_of(brief): (
            datetime.fromisoformat(start),
            None if end is None else datetime.fromisoformat(end),
        )
        for brief, start, end in rows
    }


def slot_of(brief: str) -> str:
    match re.search(r"^Reviewer: (\S+)$", brief, re.MULTILINE):
        case None:
            raise AssertionError(f"a span's brief names no reviewer: {brief}")
        case found:
            return found[1]
