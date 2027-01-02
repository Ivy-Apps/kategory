"""The files agy's hooks keep between their calls, under
`$XDG_STATE_HOME/kategory-antigravity/`:

    tmp/                                files not renamed yet
    launches/<conversation>             the last launch id, which env.sh reads
    addresses/<launch>                  the local address and token of an agy that
                                        runs, which env.sh writes: a secret
    notes/<conversation>/<ns>-<uuid>    text for the next PreInvocation; a `+` at
                                        the end for each cut before it
    rules/<conversation>/<sha256>       empty: this rule was given
    children/<root>/<child>             its starter's id, empty while unknown

Each function raises ValueError on an id that is no canonical UUID, before it
builds a path, and OSError on a file it cannot read. A missing or broken id
file reads as unknown.

    open_store(env) -> Store

    parse_launch(text) -> LaunchId
    write_launch(store, conversation, launch)
    read_launch(store, conversation) -> LaunchId | None    None: unknown
    forget_address(store, launch)                          once its agy has ended

    write_note(store, conversation, text, time_ns, note)
    read_notes(store, conversation) -> tuple[Note, ...]    oldest first
    split_sent(store, read, left) -> tuple[Path, ...]      the files of what is sent

`split_sent` comes before the answer, with all the notes that were read and
agy_protocol's `Flushed.left`. It removes nothing: hook-wrapper.sh removes those
files once the answer is out. A hook that dies in between gives a note twice,
never not at all.

    rule_given(store, conversation, rule) -> bool
    mark_rule(store, conversation, rule)                   once its note is written

    register_child(store, root, child, StarterUnknown() | StartedBy(id))
    starter(store, root, child) -> StarterUnknown | StartedBy
    children(store, root) -> tuple[ConversationId, ...]
    victims(store, root, caller, KillNamed | KillAll) -> tuple[ConversationId, ...]
    with stopping(store, root, own) as running: ...

Dispatch agentStop inside `stopping`: no child is registered meanwhile, so
`running` holds every one the kernel knows. Registering inside it deadlocks.
"""

import fcntl
import os
import tempfile
from collections.abc import Generator, Mapping, Sequence
from contextlib import contextmanager, suppress
from dataclasses import dataclass
from hashlib import sha256
from pathlib import Path
from typing import NewType
from uuid import UUID

from agent_hook import state_home
from agy_protocol import ConversationId, KillAll, KillNamed, conversation_id

# The folder, which exists.
Store = NewType("Store", Path)
# A canonical UUID, one per launch of agy.
LaunchId = NewType("LaunchId", str)


@dataclass(frozen=True, slots=True)
class Note:
    file: Path
    text: str


@dataclass(frozen=True, slots=True)
class StarterUnknown:
    """The child began before its spawn call returned."""


@dataclass(frozen=True, slots=True)
class StartedBy:
    id: ConversationId


type Starter = StarterUnknown | StartedBy


def open_store(env: Mapping[str, str]) -> Store:
    match state_home(env):
        case None:
            raise ValueError("neither XDG_STATE_HOME nor HOME is an absolute path")
        case home:
            # First and by itself: mkdir gives missing parents the default mode.
            return Store(made(home / "kategory-antigravity"))


# ---- Launches ----------------------------------------------------------------


def parse_launch(text: str) -> LaunchId:
    return LaunchId(conversation_id(text))


def write_launch(store: Store, conversation: ConversationId, launch: LaunchId) -> None:
    replace(store, named(store / "launches", conversation), parse_launch(launch))


def read_launch(store: Store, conversation: ConversationId) -> LaunchId | None:
    match read_id(named(store / "launches", conversation)):
        case None:
            return None
        case launch:
            return LaunchId(launch)


def forget_address(store: Store, launch: LaunchId) -> None:
    """It has none when no agent ran a shell command."""
    named(store / "addresses", conversation_id(launch)).unlink(missing_ok=True)


# ---- Notes -------------------------------------------------------------------


def write_note(
    store: Store, conversation: ConversationId, text: str, time_ns: int, note: UUID
) -> None:
    replace(store, named(store / "notes", conversation) / f"{time_ns}-{note}", text)


def read_notes(store: Store, conversation: ConversationId) -> tuple[Note, ...]:
    files = sorted(listed(named(store / "notes", conversation)), key=note_order)
    # Bytes, as reading text would turn `\r\n` into `\n`.
    return tuple(Note(file, file.read_bytes().decode()) for file in files)


def split_sent(
    store: Store, read: Sequence[Note], left: Sequence[str]
) -> tuple[Path, ...]:
    """`left` are the last of `read`, the first of them maybe only its unsent
    tail. That becomes a note of its own, right after the one it is cut from. The
    name is fixed, so the same cut after a lost answer adds no second tail."""
    whole = len(read) - len(left)
    sent = [note.file for note in read[:whole]]
    for note, text in zip(read[whole:], left, strict=True):
        if text != note.text:
            replace(store, note.file.with_name(f"{note.file.name}+"), text)
            sent.append(note.file)
    return tuple(sent)


def note_order(file: Path) -> tuple[int, str]:
    time_ns, _, note = file.name.partition("-")
    return int(time_ns), note


# ---- Rules -------------------------------------------------------------------


def rule_given(store: Store, conversation: ConversationId, rule: Path) -> bool:
    return rule_marker(store, conversation, rule).exists()


def mark_rule(store: Store, conversation: ConversationId, rule: Path) -> None:
    marker = rule_marker(store, conversation, rule)
    _ = made(marker.parent)
    create_empty(marker)


def rule_marker(store: Store, conversation: ConversationId, rule: Path) -> Path:
    name = sha256(os.fsencode(rule)).hexdigest()
    return named(store / "rules", conversation) / name


# ---- Children ----------------------------------------------------------------


def register_child(
    store: Store, root: ConversationId, child: ConversationId, by: Starter
) -> None:
    """Its SessionStart and its starter's PostToolUse both call this, in either
    order: a known starter stays."""
    siblings = named(store / "children", root)
    file = named(siblings, child)
    with locked(made(siblings)):
        match by:
            case StarterUnknown():
                create_empty(file)
            case StartedBy(starter_id):
                replace(store, file, conversation_id(starter_id))


def starter(store: Store, root: ConversationId, child: ConversationId) -> Starter:
    return read_starter(named(named(store / "children", root), child))


def children(store: Store, root: ConversationId) -> tuple[ConversationId, ...]:
    """Every known child of the session, the ended ones too."""
    files = listed(named(store / "children", root))
    return tuple(conversation_id(file.name) for file in files)


def victims(
    store: Store,
    root: ConversationId,
    caller: ConversationId,
    target: KillNamed | KillAll,
) -> tuple[ConversationId, ...]:
    """Whom a kill by `caller` stopped, each once."""
    files = listed(named(store / "children", root))
    starters = {conversation_id(file.name): read_starter(file) for file in files}
    match target:
        case KillNamed(ids):
            return subtree(starters, ids)
        case KillAll() if caller == root:
            # Every child of the session is below it, also one whose starter is
            # unknown.
            return tuple(starters)
        case KillAll():
            return subtree(starters, (caller,))[1:]


@contextmanager
def stopping(
    store: Store, root: ConversationId, own: ConversationId
) -> Generator[tuple[ConversationId, ...]]:
    """Every known child but `own`. An ended one is among them: the kernel
    closes the span of a child that is missing, and ignores an ended one."""
    siblings = made(named(store / "children", root))
    with locked(siblings):
        yield tuple(child for child in children(store, root) if child != own)


def subtree(
    starters: Mapping[ConversationId, Starter], tops: Sequence[ConversationId]
) -> tuple[ConversationId, ...]:
    """`tops`, then all below them."""
    found = list(dict.fromkeys(tops))
    # The loop also visits what it appends.
    for each in found:
        found.extend(
            child
            for child, by in starters.items()
            if by == StartedBy(each) and child not in found
        )
    return tuple(found)


def read_starter(file: Path) -> Starter:
    match read_id(file):
        case None:
            return StarterUnknown()
        case starter_id:
            return StartedBy(starter_id)


# ---- Files -------------------------------------------------------------------


def named(folder: Path, name: ConversationId) -> Path:
    """The one place an id becomes a path."""
    return folder / conversation_id(name)


def made(folder: Path) -> Path:
    folder.mkdir(mode=0o700, parents=True, exist_ok=True)
    return folder


def listed(folder: Path) -> tuple[Path, ...]:
    try:
        return tuple(sorted(folder.iterdir()))
    except FileNotFoundError:
        return ()


def read_id(file: Path) -> ConversationId | None:
    try:
        return conversation_id(file.read_bytes().decode())
    except (FileNotFoundError, ValueError):
        return None


def create_empty(file: Path) -> None:
    """One that is there already keeps what it holds."""
    with suppress(FileExistsError):
        file.touch(mode=0o600, exist_ok=False)


def replace(store: Store, file: Path, text: str) -> None:
    """A reader sees the old file or the new one, never a part."""
    content = text.encode()
    _ = made(file.parent)
    descriptor, temporary = tempfile.mkstemp(dir=made(store / "tmp"))
    with os.fdopen(descriptor, "wb") as stream:
        _ = stream.write(content)
    _ = Path(temporary).replace(file)


@contextmanager
def locked(folder: Path) -> Generator[None]:
    """The kernel frees the lock of a process that died."""
    descriptor = os.open(folder, os.O_RDONLY | os.O_DIRECTORY)
    try:
        fcntl.flock(descriptor, fcntl.LOCK_EX)
        yield
    finally:
        os.close(descriptor)
