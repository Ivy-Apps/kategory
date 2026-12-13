"""Claude Code rule files: their front matter, their `paths:` globs and which
rules a touched file loads.

Follows Claude Code's "Path-specific rules" (code.claude.com/docs/en/memory):
`.claude/rules/**/*.md`, a rule with no `paths:` always loads, else it loads
when a touched path matches one of its globs. `ctx` lists the rules of a git
tree with it; `load_rules` reads them from a working directory for an agent
that does not load them itself. Stdlib only.
"""

import os
from collections.abc import Callable
from dataclasses import dataclass
from itertools import pairwise
from pathlib import Path, PurePosixPath

# A rule file's front matter lines, None when it has none.
type Front = list[str] | None

# Claude Code's cap on one rule's text, in characters; it keeps the start.
MAX_CHARS = 40_000


@dataclass(frozen=True)
class Scoped:
    """Rule files under `folder` at the repo root, at any depth, named
    `*<suffix>`; each listed when `applies(its front matter, touched)`."""

    folder: str
    suffix: str
    applies: Callable[[Front, list[PurePosixPath]], bool]


@dataclass(frozen=True)
class Rule:
    """A rule that applies: its file and its text, front matter stripped and
    capped at `MAX_CHARS` with a marker that says where the rest is."""

    path: Path
    text: str


@dataclass(frozen=True)
class ReadFailure:
    """A rule file that is there but could not be read."""

    path: Path
    error: str


@dataclass(frozen=True)
class Loaded:
    rules: list[Rule]
    failures: list[ReadFailure]


def load_rules(root: Path, file_path: str | None) -> Loaded:
    """The rules under `root`'s `.claude/rules` that apply when `file_path` is
    touched, or no file (None), in path order. Rules with no `paths:` apply to
    every call: the caller loads each once per session. Claude Code loads
    those at launch; an agent that calls this on a tool call loads them on
    the first one. Nothing loads when `root` is the home folder: its
    `.claude/rules` are the user's, not a project's. Nor when the rules
    folder resolves out of `root`: a checkout linking it to `/` would walk
    the whole disk on every call."""
    real_root = root.resolve()
    folder = root / CLAUDE_RULES.folder
    if real_root == Path.home().resolve() or not folder.resolve().is_relative_to(
        real_root
    ):
        return Loaded([], [])
    touched = [] if file_path is None else touched_path(root, file_path)
    rules: list[Rule] = []
    failures: list[ReadFailure] = []
    for path in sorted(folder.rglob(f"*{CLAUDE_RULES.suffix}")):
        match read_rule(real_root, path):
            case None:
                pass
            case ReadFailure() as failure:
                failures.append(failure)
            case text if CLAUDE_RULES.applies(front_matter(text), touched):
                rules.append(Rule(path, capped(path, without_front_matter(text))))
            case _:
                pass
    return Loaded(rules, failures)


def touched_path(root: Path, file_path: str) -> list[PurePosixPath]:
    """`file_path`, absolute or relative to `root`, as a path inside `root`;
    none when it is `root` itself or outside it, where no glob may match
    (`../x.py` matches `**/*.py`)."""
    base = Path(os.path.normpath(root.absolute()))
    full = Path(os.path.normpath(base / file_path))
    match full.is_relative_to(base) and full != base:
        case True:
            return [PurePosixPath(full.relative_to(base).as_posix())]
        case False:
            return []


def read_rule(real_root: Path, path: Path) -> str | ReadFailure | None:
    """A rule file's text, undecodable bytes replaced. None, silently, for a
    path that is no regular file (a folder named `x.md`, a FIFO, a dangling
    link) or a link out of `real_root`. Claude Code follows such a link once
    the user approves it; no one approves here, so it is skipped."""
    match path.resolve().is_relative_to(real_root) and path.is_file():
        case False:
            return None
        case True:
            try:
                return path.read_text(errors="replace")
            except OSError as error:
                return ReadFailure(path, error.strerror or str(error))


def without_front_matter(text: str) -> str:
    match front_matter(text):
        case None:
            return text
        case front:
            return "".join(text.splitlines(keepends=True)[len(front) + 2 :])


def capped(path: Path, text: str) -> str:
    match len(text) > MAX_CHARS:
        case True:
            return (
                f"{text[:MAX_CHARS]}\n\n[Rule cut at {MAX_CHARS:,} characters."
                f" Read {path} for the rest.]"
            )
        case False:
            return text


def claude_rule(front: Front, touched: list[PurePosixPath]) -> bool:
    """A rule with no `paths:` always loads, as in Claude Code."""
    match front_list(front, "paths"):
        case None:
            return True
        case globs:
            return any(matches(g, str(path)) for g in globs for path in touched)


CLAUDE_RULES = Scoped(".claude/rules/", ".md", claude_rule)


def front_matter(text: str) -> Front:
    """The lines of a rule's leading `---` block; None when it has none or the
    block never closes."""
    match text.splitlines():
        case ["---", *rest] if "---" in rest:
            return rest[: rest.index("---")]
        case _:
            return None


def front_list(front: Front, name: str) -> list[str] | None:
    """The values of top-level key `name`: a YAML block list or a comma string;
    a scalar is a one-item list. None when there are none, which Claude Code
    reads as "always load" for `paths`."""
    lines = front or []
    for i, line in enumerate(lines):
        key, colon, value = line.partition(":")
        match (key == name, colon, uncommented(value)):
            case (True, ":", ""):
                return block_list(lines[i + 1 :]) or None
            case (True, ":", inline):
                return comma_list(inline) or None
            case _:
                pass
    return None


def block_list(lines: list[str]) -> list[str]:
    """`- item` lines up to the first line that is none, skipping blanks and
    `#` comments."""
    items: list[str] = []
    for line in lines:
        match line.strip():
            case "" | "-":
                continue
            case comment if comment.startswith("#"):
                continue
            case item if item.startswith("- "):
                items.append(scalar(item[2:]))
            case _:
                break
    return [item for item in items if item]


def comma_list(value: str) -> list[str]:
    """`a, b` or `"a, b"`; a comma inside `{}` is a brace group's, not a
    separator."""
    parts = [p.strip() for p in top_level_split(scalar(value))]
    return [part for part in parts if part]


def top_level_split(text: str) -> list[str]:
    parts: list[str] = []
    depth, begin = 0, 0
    for i, char in enumerate(text):
        match char:
            case "{":
                depth += 1
            case "}":
                depth = max(depth - 1, 0)
            case "," if depth == 0:
                parts.append(text[begin:i])
                begin = i + 1
            case _:
                pass
    return [*parts, text[begin:]]


def scalar(text: str) -> str:
    """A YAML scalar's text: quotes dropped, a bare one's ` #` comment cut.
    Escapes are not decoded."""
    text = text.strip()
    match text[:1]:
        case '"' | "'" as quote if quote in text[1:]:
            return text[1 : text.index(quote, 1)]
        case _:
            return uncommented(text)


def uncommented(text: str) -> str:
    stripped = text.strip()
    return "" if stripped.startswith("#") else stripped.partition(" #")[0].strip()


def matches(pattern: str, path: str) -> bool:
    """Whether a Claude Code rule's `paths:` glob matches a repo path, per the
    "Path-specific rules" docs: `{a,b}` expands; a pattern holding a `/`
    anywhere is anchored at the root (as in gitignore), else it matches at any
    depth; `\\[` is a literal `[`; an unclosed `[` matches nothing."""
    return any(matches_one(p, PurePosixPath(path)) for p in expand_braces(pattern))


def matches_one(pattern: str, path: PurePosixPath) -> bool:
    glob = pattern.removeprefix("/").replace("\\[", "[[]")
    match (glob, "/" in pattern):
        case ("", _):
            return False
        case (_, _) if unclosed_bracket(glob):
            return False
        case (_, True):
            return path.full_match(glob)
        case (_, False):
            return path.full_match(glob) or path.full_match(f"**/{glob}")


def unclosed_bracket(glob: str) -> bool:
    """A `[` with no `]` after it; `[]...]` and `[!]...]` hold a literal `]`."""
    i = glob.find("[")
    while i != -1:
        body = i + 1
        body += glob[body : body + 1] in {"!", "^"}
        body += glob[body : body + 1] == "]"
        close = glob.find("]", body)
        if close == -1:
            return True
        i = glob.find("[", close + 1)
    return False


def expand_braces(pattern: str) -> list[str]:
    """Bash brace expansion: `{a,b}` gives one pattern per item, groups
    multiply; a group with no comma, or unclosed, stays literal."""
    depth, begin, commas = 0, 0, list[int]()
    for i, char in enumerate(pattern):
        match char:
            case "{":
                if depth == 0:
                    begin, commas = i, []
                depth += 1
            case "," if depth == 1:
                commas.append(i)
            case "}" if depth > 0:
                depth -= 1
                if depth == 0 and commas:
                    head, tail = pattern[:begin], pattern[i + 1 :]
                    return [
                        expanded
                        for a, b in pairwise([begin, *commas, i])
                        for expanded in expand_braces(head + pattern[a + 1 : b] + tail)
                    ]
            case _:
                pass
    return [pattern]
