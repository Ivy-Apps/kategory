"""agy_store.py on a real folder."""

import stat
import tempfile
from collections.abc import Callable, Mapping
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from threading import Barrier, Thread
from uuid import UUID

import pytest
from agy_payloads import CHILD_ID, LEAD_ID, SIBLING_ID
from agy_protocol import ConversationId, KillAll, KillNamed, flush
from agy_store import (
    LaunchId,
    StartedBy,
    Starter,
    StarterUnknown,
    Store,
    children,
    forget_address,
    mark_rule,
    open_store,
    parse_launch,
    read_launch,
    read_notes,
    register_child,
    rule_given,
    split_sent,
    starter,
    stopping,
    victims,
    write_launch,
    write_note,
)
from hypothesis import given
from hypothesis import strategies as st

LEAD = ConversationId(LEAD_ID)
CHILD = ConversationId(CHILD_ID)
SIBLING = ConversationId(SIBLING_ID)
GRANDCHILD = ConversationId("00000000-0000-4000-8000-00000000000a")
GREAT_GRANDCHILD = ConversationId("00000000-0000-4000-8000-00000000000b")
LAUNCH = parse_launch("00000000-0000-4000-8000-0000000000f1")
NEXT_LAUNCH = parse_launch("00000000-0000-4000-8000-0000000000f2")
WRITERS = 16

NOT_IDS = ["", "../../etc/passwd", "..", LEAD_ID.replace("-", ""), f"{LEAD_ID}\n"]

ID_USES: Mapping[str, Callable[[Store, ConversationId], object]] = {
    "write_launch": lambda s, i: write_launch(s, i, LAUNCH),
    "write_launch's launch": lambda s, i: write_launch(s, LEAD, LaunchId(i)),
    "read_launch": read_launch,
    "forget_address": lambda s, i: forget_address(s, LaunchId(i)),
    "write_note": lambda s, i: write_note(s, i, "text", 1, note_id(1)),
    "read_notes": read_notes,
    "rule_given": lambda s, i: rule_given(s, i, Path("/rule")),
    "mark_rule": lambda s, i: mark_rule(s, i, Path("/rule")),
    "children": children,
    "register_child's root": lambda s, i: register_child(s, i, CHILD, StarterUnknown()),
    "register_child's child": lambda s, i: register_child(s, LEAD, i, StarterUnknown()),
    "register_child's starter": lambda s, i: register_child(
        s, LEAD, CHILD, StartedBy(i)
    ),
    "starter's root": lambda s, i: starter(s, i, CHILD),
    "starter's child": lambda s, i: starter(s, LEAD, i),
    "victims": lambda s, i: victims(s, i, LEAD, KillAll()),
    "stopping": lambda s, i: stopping(s, i, CHILD).__enter__(),
}


@pytest.fixture
def store(tmp_path: Path) -> Store:
    return open_store({"XDG_STATE_HOME": str(tmp_path)})


def note_id(number: int) -> UUID:
    return UUID(int=number)


def texts(store: Store) -> tuple[str, ...]:
    return tuple(note.text for note in read_notes(store, LEAD))


def removed(files: tuple[Path, ...]) -> None:
    """As hook-wrapper.sh does once the answer is out."""
    for file in files:
        file.unlink()


def at_once[R](act: Callable[[int], R]) -> list[R]:
    """`act` from 16 threads that start together."""
    ready = Barrier(WRITERS)

    def run(number: int) -> R:
        _ = ready.wait()
        return act(number)

    with ThreadPoolExecutor(WRITERS) as pool:
        return list(pool.map(run, range(WRITERS)))


# ---- The folder --------------------------------------------------------------


def test_only_the_user_can_enter_the_folder(tmp_path: Path) -> None:
    store = open_store({"XDG_STATE_HOME": str(tmp_path / "new" / "state")})

    assert store == tmp_path / "new" / "state" / "kategory-antigravity"
    assert stat.S_IMODE(store.stat().st_mode) == 0o700


def test_no_state_home_is_an_error() -> None:
    with pytest.raises(ValueError, match="neither XDG_STATE_HOME nor HOME"):
        _ = open_store({"XDG_STATE_HOME": "relative"})


@pytest.mark.parametrize("text", NOT_IDS)
@pytest.mark.parametrize("use", ID_USES.values(), ids=ID_USES.keys())
def test_an_id_that_is_no_canonical_uuid_is_refused_and_writes_nothing(
    store: Store, use: Callable[[Store, ConversationId], object], text: str
) -> None:
    with pytest.raises(ValueError, match="UUID"):
        _ = use(store, ConversationId(text))

    assert [path for path in store.rglob("*") if path.is_file()] == []


# ---- Launches ----------------------------------------------------------------


def test_the_last_launch_is_kept_as_env_sh_reads_it(store: Store) -> None:
    write_launch(store, LEAD, LAUNCH)
    write_launch(store, LEAD, NEXT_LAUNCH)

    assert read_launch(store, LEAD) == NEXT_LAUNCH
    assert (store / "launches" / LEAD).read_bytes() == NEXT_LAUNCH.encode()


@pytest.mark.parametrize("content", [None, b"", b"\xff", LAUNCH.encode() + b"\n"])
def test_a_missing_or_broken_launch_is_unknown(
    store: Store, content: bytes | None
) -> None:
    write_launch(store, LEAD, LAUNCH)
    file = store / "launches" / LEAD
    if content is None:
        file.unlink()
    else:
        _ = file.write_bytes(content)

    assert read_launch(store, LEAD) is None


def test_an_unreadable_launch_raises(store: Store) -> None:
    # A folder in its place: root, as in some sandboxes, reads any file.
    (store / "launches" / LEAD).mkdir(parents=True)

    with pytest.raises(OSError, match="directory"):
        _ = read_launch(store, LEAD)


# ---- Notes -------------------------------------------------------------------


def test_no_note_is_lost_when_many_write_at_once(store: Store) -> None:
    _ = at_once(lambda n: write_note(store, LEAD, f"note {n}", 7, note_id(n)))

    assert sorted(texts(store)) == sorted(f"note {n}" for n in range(WRITERS))


def test_notes_are_read_oldest_first_and_stay(store: Store) -> None:
    write_note(store, LEAD, "third", 1000, note_id(1))
    write_note(store, LEAD, "first", 99, note_id(3))
    write_note(store, LEAD, "second", 100, note_id(2))
    write_note(store, CHILD, "another conversation's", 1, note_id(4))

    assert texts(store) == ("first", "second", "third")
    assert texts(store) == ("first", "second", "third")


@given(text=st.text(st.characters(codec="utf-8")))
def test_a_note_is_read_as_it_was_written(text: str) -> None:
    with tempfile.TemporaryDirectory() as home:
        store = open_store({"XDG_STATE_HOME": home})

        write_note(store, LEAD, text, 1, note_id(1))

        assert texts(store) == (text,)


def test_a_sent_note_stays_until_its_file_is_removed(store: Store) -> None:
    write_note(store, LEAD, "sent", 1, note_id(1))
    read = read_notes(store, LEAD)
    write_note(store, LEAD, "came later", 2, note_id(2))

    files = split_sent(store, read, ())

    assert texts(store) == ("sent", "came later")
    removed(files)
    assert texts(store) == ("came later",)


@given(
    notes=st.lists(st.text(st.characters(codec="utf-8"), max_size=10), max_size=3),
    answer_bytes=st.integers(100, 400),
    lost=st.sets(st.integers(0, 29)),
)
def test_each_note_arrives_once_and_whole_though_answers_are_lost(
    notes: list[str], answer_bytes: int, lost: set[int]
) -> None:
    with tempfile.TemporaryDirectory() as home:
        store = open_store({"XDG_STATE_HOME": home})
        for number, text in enumerate(notes):
            # One time for all, as rules have.
            write_note(store, LEAD, text, 0, note_id(number))

        # An answer carries at least one of the 30 characters there are at most.
        arrived = ""
        for number in range(60):
            read = read_notes(store, LEAD)
            left = flush([note.text for note in read], 4, answer_bytes).left
            before, after = "".join(n.text for n in read), "".join(left)
            files = split_sent(store, read, left)
            if number not in lost:
                arrived += before.removesuffix(after)
                removed(files)

        assert arrived == "".join(notes)
        assert texts(store) == ()


# ---- Rules -------------------------------------------------------------------


def test_a_marked_rule_is_given_to_its_conversation_alone(store: Store) -> None:
    rule = Path("/work/.claude/rules/a.md")
    assert not rule_given(store, LEAD, rule)

    _ = at_once(lambda _: mark_rule(store, LEAD, rule))

    assert rule_given(store, LEAD, rule)
    assert not rule_given(store, LEAD, Path("/work/.claude/rules/b.md"))
    assert not rule_given(store, CHILD, rule)


# ---- Children ----------------------------------------------------------------


@pytest.mark.parametrize(
    "calls",
    [
        pytest.param((StarterUnknown(), StartedBy(LEAD)), id="session start first"),
        pytest.param((StartedBy(LEAD), StarterUnknown()), id="spawn's return first"),
    ],
)
def test_the_starter_of_a_child_is_kept_in_either_order(
    store: Store, calls: tuple[Starter, ...]
) -> None:
    for by in calls:
        register_child(store, LEAD, CHILD, by)

    assert starter(store, LEAD, CHILD) == StartedBy(LEAD)


def test_a_starter_is_unknown_until_the_spawn_returned(store: Store) -> None:
    register_child(store, LEAD, CHILD, StarterUnknown())

    assert starter(store, LEAD, CHILD) == StarterUnknown()
    assert starter(store, LEAD, SIBLING) == StarterUnknown()


def test_a_broken_child_file_is_an_unknown_starter(store: Store) -> None:
    register_child(store, LEAD, CHILD, StartedBy(LEAD))
    _ = (store / "children" / LEAD / CHILD).write_text("lead")

    assert starter(store, LEAD, CHILD) == StarterUnknown()


@pytest.fixture
def family(store: Store) -> Store:
    """The lead's child, grandchild and great-grandchild in a line, and the
    child's sibling, whose starter is unknown."""
    register_child(store, LEAD, CHILD, StartedBy(LEAD))
    register_child(store, LEAD, GRANDCHILD, StartedBy(CHILD))
    register_child(store, LEAD, GREAT_GRANDCHILD, StartedBy(GRANDCHILD))
    register_child(store, LEAD, SIBLING, StarterUnknown())
    return store


@pytest.mark.parametrize(
    ("caller", "target", "stopped"),
    [
        pytest.param(
            LEAD,
            KillNamed((CHILD,)),
            {CHILD, GRANDCHILD, GREAT_GRANDCHILD},
            id="a named child and all below it",
        ),
        pytest.param(
            LEAD,
            KillNamed((GRANDCHILD, CHILD, CHILD)),
            {CHILD, GRANDCHILD, GREAT_GRANDCHILD},
            id="one named twice and below another",
        ),
        pytest.param(
            CHILD,
            KillAll(),
            {GRANDCHILD, GREAT_GRANDCHILD},
            id="all below a child",
        ),
        pytest.param(
            LEAD,
            KillAll(),
            {CHILD, GRANDCHILD, GREAT_GRANDCHILD, SIBLING},
            id="all of the lead's, an unknown starter's too",
        ),
    ],
)
def test_a_kill_stops_each_agent_below_once(
    family: Store,
    caller: ConversationId,
    target: KillNamed | KillAll,
    stopped: set[ConversationId],
) -> None:
    found = victims(family, LEAD, caller, target)

    assert sorted(found) == sorted(stopped)


def test_a_child_is_a_victim_though_no_hook_registered_it(store: Store) -> None:
    assert victims(store, LEAD, LEAD, KillNamed((CHILD,))) == (CHILD,)


def test_every_known_child_but_the_stopping_one_runs(family: Store) -> None:
    with stopping(family, LEAD, CHILD) as running:
        assert sorted(running) == sorted([GRANDCHILD, GREAT_GRANDCHILD, SIBLING])


def test_no_child_is_registered_while_another_stops(store: Store) -> None:
    register_child(store, LEAD, CHILD, StartedBy(LEAD))
    late = Thread(target=register_child, args=(store, LEAD, SIBLING, StartedBy(LEAD)))

    with stopping(store, LEAD, CHILD):
        late.start()
        # Room for a missing lock to show; a held one never makes this fail.
        late.join(0.2)
        during = starter(store, LEAD, SIBLING)
    late.join()

    assert during == StarterUnknown()
    assert starter(store, LEAD, SIBLING) == StartedBy(LEAD)
