"""Which agent a launch runs, and whether the project replaces it.

    agent_names.py --lead <name> --state <agy's state folder> -- <user arguments>

It exits 0 and prints the agent's name, 1 with a reason when a place agy reads
defines that agent or our lead too, or cannot be read, and 2 for arguments it
does not take. supervise.py asks `checked_agent` the same before it tries again.

agy takes a project's agent over ours when both have one name, and says nothing.
Ours then never runs, nor do its hooks. So each place agy 1.6.5 reads agents from
is read here first. The places: https://antigravity.google/docs/customization-discovery
and the state folder, which is undocumented.

Only places are modelled, never what makes agy skip one: `exclude`, a disabled
plugin, a plugin without a manifest, `mainAgent: false`. A source outside the
project is read as documented, though agy 1.6.5 skips it. What cannot be read is
refused, as agy may read it. So this refuses more than agy would load, never less.
"""

import json
import os
import pwd
import re
import sys
from collections.abc import Hashable, Iterable, Iterator, Sequence
from dataclasses import dataclass, field
from enum import Enum
from pathlib import Path
from typing import NewType, cast, override

import yaml
from agy_project import project_root

CONFIG_FOLDERS = (".agents", ".agent", "_agents", "_agent")
# Far over any real project's: links can make a few folders an endless tree.
MOST_VISITS = 10_000

# The spellings of Go's flag package. `agy` itself refuses all after a `--`.
FLAG = re.compile(
    r"--?(?P<name>agent|settings|gemini_dir|app_data_dir|log-file|add-dir)(?:=(?P<value>.*))?",
    re.DOTALL,
)

# Of an agent to run: not empty and printable.
AgentName = NewType("AgentName", str)


@dataclass(frozen=True)
class Agent:
    """The agent to run: no other place defines its name or our lead's."""

    name: AgentName


@dataclass(frozen=True)
class BadArguments:
    reason: str


@dataclass(frozen=True)
class Refused:
    """The project, or another place agy reads, must change first."""

    reason: str


@dataclass(frozen=True)
class Places:
    """Where agy starts to look."""

    cwd: Path
    state: Path
    home: Path
    # None in a container that runs as a bare number: agy starts there too.
    user: str | None


def places_here(state: Path) -> Places:
    user = os.environ.get("USER") or _account_name()
    return Places(cwd=Path.cwd(), state=state, home=Path.home(), user=user)


def _account_name() -> str | None:
    try:
        return pwd.getpwuid(os.getuid()).pw_name
    except KeyError:
        return None


def checked_agent(
    lead: AgentName, places: Places, arguments: Sequence[str]
) -> Agent | BadArguments | Refused:
    match _parse_arguments(arguments):
        case BadArguments() as bad:
            return bad
        case _Asked(agent, added):
            name = lead if agent is None else agent
            try:
                for file, defined in _agents(places, added):
                    if defined in {name, lead}:
                        why = f"{file} defines an agent named {defined}, which agy would run"
                        return Refused(f"{why} instead of ours. Rename or remove it.")
            except _UnreadableError as error:
                return Refused(str(error))
            return Agent(name)


# ---- The user's arguments ----------------------------------------------------


@dataclass(frozen=True)
class _Asked:
    agent: AgentName | None
    added: tuple[str, ...]


def _parse_arguments(arguments: Sequence[str]) -> _Asked | BadArguments:
    """Each argument is read as a flag, also one that is another flag's value:
    telling them apart takes a table of all agy's flags."""
    agents: list[AgentName] = []
    added: list[str] = []
    for index, argument in enumerate(arguments):
        found = FLAG.fullmatch(argument)
        if found is None:
            continue
        flag, inline = found["name"], cast("str | None", found["value"])
        following = arguments[index + 1 : index + 2]
        match flag, [inline] if inline is not None else following:
            case "agent", [name] if name and name.isprintable():
                agents.append(AgentName(name))
            case "agent", _:
                return BadArguments("--agent needs the name of an agent.")
            case "add-dir", [folder]:
                added.append(folder)
            case "add-dir", _:
                return BadArguments("--add-dir needs a folder.")
            case _:
                return BadArguments(f"--{flag} is set by this launcher.")
    match agents:
        case []:
            return _Asked(None, tuple(added))
        case [agent]:
            return _Asked(agent, tuple(added))
        case _:
            return BadArguments("--agent can be given only once.")


# ---- The places --------------------------------------------------------------


class _UnreadableError(Exception):
    """A place that may define an agent, but not one we can read."""

    def __init__(self, place: Path | str, why: object) -> None:
        super().__init__(f"{place} cannot be checked for agents: {why}")


type _Found = Iterator[tuple[Path, str]]


def _agents(places: Places, added: Iterable[str]) -> _Found:
    """Each agent of each place, with its file."""
    walk = _Walk(places.home)
    yield from walk.folder(places.state, ())
    yield from _workspace(walk, places.cwd, places.user)
    for given in added:
        folder = _added_folder(places.cwd, places.home, given)
        if not folder.is_dir():
            raise _UnreadableError(folder, "--add-dir names no folder")
        yield from _workspace(walk, folder, places.user)


def _added_folder(cwd: Path, home: Path, given: str) -> Path:
    if not given.startswith("file:"):
        return _absolute(cwd, given, home)
    try:
        return Path.from_uri(given)
    except ValueError as error:
        raise _UnreadableError(given, error) from error


def _workspace(walk: "_Walk", start: Path, user: str | None) -> _Found:
    root = project_root(start)
    levels = (start, *start.parents)
    for level in levels[: levels.index(root) + 1]:
        for name in CONFIG_FOLDERS:
            yield from walk.folder(level / name, (level, root))
    settings = root / ".gemini" / "config.json"
    if not os.path.lexists(settings):
        return
    match _json_object(settings).get("personal_customization_dir"):
        case None:
            return
        case str(path):
            named = path if user is None else path.replace("{user}", user)
            if "{user}" in named:
                raise _UnreadableError(settings, f"{path} needs USER, which is unset")
            # Often missing: the project sets it for all, and not each has one.
            personal = _absolute(root, named, walk.home)
            for name in CONFIG_FOLDERS:
                yield from walk.folder(personal / name, (root,))
        case _:
            raise _UnreadableError(settings, "personal_customization_dir is no text")


class _ManifestKind(Enum):
    """What a manifest lists, by its file name in a folder of customizations."""

    AGENTS = "agents.json"
    PLUGINS = "plugins.json"


@dataclass(frozen=True)
class _Walk:
    home: Path
    # With the bases: one manifest can name other files from another base. Without
    # their order: `targets` tries each, and n bases have n! orders.
    seen: set[tuple[Path, frozenset[Path]]] = field(default_factory=set)

    def is_new(self, place: Path, bases: tuple[Path, ...]) -> bool:
        visit = (place, frozenset(bases))
        if visit in self.seen:
            return False
        if len(self.seen) == MOST_VISITS:
            raise _UnreadableError(place, "too many folders and manifests lead to it")
        self.seen.add(visit)
        return True

    def folder(self, folder: Path, bases: tuple[Path, ...]) -> _Found:
        """A folder of customizations: a config folder, a plugin or the state
        folder. `bases` are what a relative path in its manifests starts from."""
        if not folder.is_dir() or not self.is_new(folder, bases):
            return
        yield from _agent_files(folder / "agents")
        for kind in _ManifestKind:
            manifest = folder / kind.value
            if os.path.lexists(manifest):
                yield from self.manifest(kind, manifest, bases)
        for plugin in _children(folder / "plugins"):
            yield from self.plugin(plugin, bases)

    def plugin(self, plugin: Path, bases: tuple[Path, ...]) -> _Found:
        # Each base once: a plugin that leads back to itself is then not new.
        yield from self.folder(plugin, tuple(dict.fromkeys((plugin, *bases))))

    def manifest(
        self, kind: _ManifestKind, file: Path, bases: tuple[Path, ...]
    ) -> _Found:
        if not self.is_new(file, bases):
            return
        manifest = _parse_manifest(file)
        for entry in manifest.entries:
            for target in self.targets(file, entry.path, bases):
                nested = (
                    target / f"{item}{suffix}"
                    for item in entry.include_only
                    for suffix in ("", ".md")
                )
                for each in (target, *filter(os.path.lexists, nested)):
                    yield from self.entry(kind, each, bases)
        for path in manifest.inherits:
            for target in self.targets(file, path, bases):
                # Documented for a manifest in another project's config folder.
                own = (target.parent, target.parent.parent)
                yield from self.manifest(
                    kind, target, tuple(dict.fromkeys((*bases, *own)))
                )

    def entry(
        self, kind: _ManifestKind, target: Path, bases: tuple[Path, ...]
    ) -> _Found:
        match kind:
            case _ManifestKind.AGENTS if target.is_dir():
                yield from _agent_files(target)
            case _ManifestKind.AGENTS:
                yield from _agent_file(target)
            case _ManifestKind.PLUGINS:
                for plugin in (target, *_children(target)):
                    yield from self.plugin(plugin, bases)

    def targets(self, file: Path, path: str, bases: tuple[Path, ...]) -> list[Path]:
        """What `path` can mean: agy takes the first base that has it."""
        if "://" in path:
            raise _UnreadableError(file, f"{path} is no path")
        rooted = path == "~" or path.startswith(("/", "~/"))
        starts = (self.home,) if rooted else bases
        paths = dict.fromkeys(_absolute(base, path, self.home) for base in starts)
        found = [each for each in paths if each.exists()]
        if not found:
            raise _UnreadableError(file, f"there is no {path}")
        return found


def _absolute(base: Path, path: str, home: Path) -> Path:
    """As agy, `~user` is a plain name, and `..` goes before links are followed."""
    match path.split("/", 1):
        case ["~"]:
            return home
        case ["~", rest]:
            return Path(os.path.normpath(f"{home}/{rest}"))
        case _:
            return Path(os.path.normpath(base / path))


# ---- Files -------------------------------------------------------------------


def _agent_files(folder: Path) -> _Found:
    """`<any>.md` and `<any>/agent.md`. In any case, for a disk that ignores it."""
    for child in _children(folder):
        if child.is_dir():
            for file in _children(child):
                if file.name.casefold() == "agent.md":
                    yield from _agent_file(file)
        elif child.name.casefold().endswith(".md"):
            yield from _agent_file(child)


def _children(folder: Path) -> list[Path]:
    if not os.path.lexists(folder):
        return []
    try:
        return sorted(folder.iterdir())
    except NotADirectoryError:
        return []
    except OSError as error:
        raise _UnreadableError(folder, error.strerror) from error


def _agent_file(file: Path) -> _Found:
    match _frontmatter(file):
        # PyYAML makes two halves of an escaped surrogate pair, not its character.
        case {"name": str(name)} if not re.search("[\ud800-\udfff]", name):
            yield file, name
        case {"name": _}:
            raise _UnreadableError(file, "its name is no text")
        case _:
            pass


def _text(file: Path) -> str:
    # A pipe would never end.
    if not file.is_file():
        raise _UnreadableError(file, "it is no file")
    try:
        return file.read_bytes().decode("utf-8-sig")
    except (OSError, UnicodeDecodeError) as error:
        raise _UnreadableError(file, error) from error


def unique[K: Hashable, V](pairs: Iterable[tuple[K, V]]) -> dict[K, V]:
    """Readers disagree on which of two equal keys counts."""
    result: dict[K, V] = {}
    for key, value in pairs:
        if key in result:
            raise ValueError(f"the key {key} is there twice")
        result[key] = value
    return result


# ---- YAML --------------------------------------------------------------------


class _Loader(yaml.SafeLoader):
    @override
    def compose_mapping_node(self, anchor: dict[object, yaml.Node]) -> yaml.MappingNode:
        """Here, as a `<<` is not yet merged: a key beside it may be in it too."""
        node = super().compose_mapping_node(anchor)
        pairs = cast("list[tuple[yaml.Node, yaml.Node]]", node.value)
        scalars = [key for key, _ in pairs if isinstance(key, yaml.ScalarNode)]
        _ = unique((cast("str", key.value), None) for key in scalars)
        return node


def _frontmatter(file: Path) -> dict[str, object]:
    lines = _text(file).split("\n")
    # agy allows blanks around a fence, and blank lines before the first.
    filled = [index for index, line in enumerate(lines) if line.strip()]
    fences = [index for index in filled if lines[index].strip() == "---"]
    if not fences or fences[0] != filled[0]:
        return {}
    if len(fences) == 1:
        raise _UnreadableError(file, "its frontmatter has no end")
    read = _yaml(file, "\n".join(lines[fences[0] + 1 : fences[1]]))
    match read:
        case None:
            return {}
        # agy also takes `!!binary` for a key, which is no text here.
        case dict() if all(
            isinstance(key, str) for key in cast("dict[object, object]", read)
        ):
            return cast("dict[str, object]", read)
        case _:
            raise _UnreadableError(file, "its frontmatter is no mapping of names")


def _yaml(file: Path, text: str) -> object:
    try:
        return cast("object", _Loader(text).get_single_data())
    # The last three: PyYAML lets them out on a bad `!!bool`, `!!timestamp` or
    # `!!int`, and on deep nesting.
    except (
        yaml.YAMLError,
        ValueError,
        LookupError,
        AttributeError,
        RecursionError,
    ) as error:
        raise _UnreadableError(file, error) from error


# ---- JSON --------------------------------------------------------------------


@dataclass(frozen=True)
class _Entry:
    path: str
    include_only: tuple[str, ...]


@dataclass(frozen=True)
class _Manifest:
    entries: tuple[_Entry, ...]
    inherits: tuple[str, ...]


def _parse_manifest(file: Path) -> _Manifest:
    manifest = _json_object(file)
    return _Manifest(
        entries=tuple(
            _parse_entry(file, each) for each in _items(file, manifest, "entries")
        ),
        inherits=tuple(
            _parse_entry(file, each).path for each in _items(file, manifest, "inherits")
        ),
    )


def _parse_entry(file: Path, entry: object) -> _Entry:
    match entry:
        case {"path": str(path)}:
            items = _items(file, cast("dict[str, object]", entry), "include_only")
            names = tuple(item for item in items if isinstance(item, str))
            if len(names) == len(items):
                return _Entry(path, names)
        case _:
            pass
    raise _UnreadableError(file, "an entry is not as documented")


def _items(file: Path, holder: dict[str, object], key: str) -> list[object]:
    items = holder.get(key, [])
    if not isinstance(items, list):
        raise _UnreadableError(file, f"{key} is no list")
    return cast("list[object]", items)


def _json_object(file: Path) -> dict[str, object]:
    """Strict JSON: agy also takes comments and trailing commas."""
    text = _text(file)
    try:
        read = cast("object", json.loads(text, object_pairs_hook=_folded))
    except (ValueError, RecursionError) as error:
        why = f"{error}. Comments and trailing commas are not read"
        raise _UnreadableError(file, why) from error
    if not isinstance(read, dict):
        raise _UnreadableError(file, "it is no JSON object")
    return cast("dict[str, object]", read)


def _folded(pairs: list[tuple[str, object]]) -> dict[str, object]:
    # agy ignores case as Unicode folds it: a long s is an s.
    return unique((key.casefold(), value) for key, value in pairs)


# ---- The command -------------------------------------------------------------


def main(argv: Sequence[str]) -> int:
    match argv:
        case ["--lead", lead, "--state", state, "--", *arguments]:
            answer = checked_agent(AgentName(lead), places_here(Path(state)), arguments)
        case _:
            answer = BadArguments(
                "usage: agent_names.py --lead <name> --state <folder> -- <arguments>"
            )
    match answer:
        case Agent(name):
            print(name)
            return 0
        case Refused(reason):
            print(reason, file=sys.stderr)
            return 1
        case BadArguments(reason):
            print(reason, file=sys.stderr)
            return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
