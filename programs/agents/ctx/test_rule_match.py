"""rule_match: Claude Code's rule globs and front matter, and which rules under
a working directory's `.claude/rules` a touched file loads."""

import os
import tempfile
from pathlib import Path, PurePosixPath

import pytest
from hypothesis import given
from hypothesis import strategies as st
from rule_match import (
    MAX_CHARS,
    Loaded,
    ReadFailure,
    Rule,
    front_list,
    front_matter,
    load_rules,
    matches,
    touched_path,
)

PY_RULE = '---\npaths:\n  - "**/*.py"\n---\nPython\n'
NONE = Loaded([], [])


def rule(root: Path, name: str, text: str) -> Path:
    path = root / ".claude/rules" / name
    path.parent.mkdir(parents=True, exist_ok=True)
    _ = path.write_text(text)
    return path


def test_a_rule_without_paths_loads_with_no_touched_file(tmp_path: Path) -> None:
    path = rule(tmp_path, "always.md", "Always\n")

    assert load_rules(tmp_path, None) == Loaded([Rule(path, "Always\n")], [])


@pytest.mark.parametrize("touched", ["src/x.py", "x.py", "./src/../x.py"])
def test_a_pathed_rule_loads_when_a_relative_touched_path_matches(
    tmp_path: Path, touched: str
) -> None:
    path = rule(tmp_path, "py.md", PY_RULE)

    assert load_rules(tmp_path, touched) == Loaded([Rule(path, "Python\n")], [])


def test_a_pathed_rule_loads_when_an_absolute_touched_path_matches(
    tmp_path: Path,
) -> None:
    path = rule(tmp_path, "py.md", PY_RULE)

    loaded = load_rules(tmp_path, str(tmp_path / "src/x.py"))

    assert loaded == Loaded([Rule(path, "Python\n")], [])


@pytest.mark.parametrize("touched", [None, "a.txt", "../x.py", "/elsewhere/x.py", "."])
def test_a_pathed_rule_stays_out_unless_an_in_root_touched_path_matches(
    tmp_path: Path, touched: str | None
) -> None:
    _ = rule(tmp_path, "py.md", PY_RULE)

    assert load_rules(tmp_path, touched) == NONE


def test_rules_load_from_any_depth_in_path_order(tmp_path: Path) -> None:
    b = rule(tmp_path, "b.md", "B")
    a = rule(tmp_path, "sub/a.md", "A")
    _ = rule(tmp_path, "notes.txt", "not a rule")

    assert load_rules(tmp_path, None) == Loaded([Rule(b, "B"), Rule(a, "A")], [])


@pytest.mark.parametrize(
    ("text", "body"),
    [
        ("---\ndescription: x\n---\nBody\nMore\n", "Body\nMore\n"),
        ("---\r\npaths:\r\n---\r\nBody\r\n", "Body\n"),
        ("---\nnever closed\n", "---\nnever closed\n"),
        ("Body\n---\n", "Body\n---\n"),
    ],
)
def test_a_rule_text_drops_its_front_matter(
    tmp_path: Path, text: str, body: str
) -> None:
    path = rule(tmp_path, "r.md", text)

    assert load_rules(tmp_path, None) == Loaded([Rule(path, body)], [])


def test_a_rule_at_the_cap_loads_whole(tmp_path: Path) -> None:
    path = rule(tmp_path, "r.md", "x" * MAX_CHARS)

    assert load_rules(tmp_path, None) == Loaded([Rule(path, "x" * MAX_CHARS)], [])


def test_a_rule_past_the_cap_keeps_its_start_and_names_its_file(
    tmp_path: Path,
) -> None:
    path = rule(tmp_path, "r.md", "x" * MAX_CHARS + "TAIL")

    [loaded] = load_rules(tmp_path, None).rules

    assert loaded.text.startswith("x" * MAX_CHARS)
    assert "TAIL" not in loaded.text
    assert f"Read {path} for the rest" in loaded.text


def test_undecodable_bytes_are_replaced(tmp_path: Path) -> None:
    path = rule(tmp_path, "r.md", "")
    _ = path.write_bytes(b"bad \xff byte\n")

    assert load_rules(tmp_path, None) == Loaded([Rule(path, "bad � byte\n")], [])


def test_a_fifo_a_folder_and_a_dangling_link_named_md_are_skipped(
    tmp_path: Path,
) -> None:
    rules = tmp_path / ".claude/rules"
    (rules / "folder.md").mkdir(parents=True)
    os.mkfifo(rules / "fifo.md")
    (rules / "dangling.md").symlink_to(tmp_path / "missing.md")

    assert load_rules(tmp_path, None) == NONE


def test_a_link_to_a_rule_inside_the_root_loads(tmp_path: Path) -> None:
    target = tmp_path / "docs/vision.md"
    target.parent.mkdir()
    _ = target.write_text("Vision\n")
    link = tmp_path / ".claude/rules/vision.md"
    link.parent.mkdir(parents=True)
    link.symlink_to("../../docs/vision.md")

    assert load_rules(tmp_path, None) == Loaded([Rule(link, "Vision\n")], [])


def test_a_link_out_of_the_root_is_skipped(tmp_path: Path) -> None:
    root = tmp_path / "repo"
    outside = tmp_path / "outside.md"
    _ = outside.write_text("Outside\n")
    link = root / ".claude/rules/outside.md"
    link.parent.mkdir(parents=True)
    link.symlink_to(outside)

    assert load_rules(root, None) == NONE


def test_a_rules_folder_linked_out_of_the_root_is_not_walked(tmp_path: Path) -> None:
    # Its rule links back into the root, so only the folder's own place keeps
    # it out: a PR linking `.claude/rules` to `/` must not walk the disk.
    root = tmp_path / "repo"
    target = root / "docs/vision.md"
    target.parent.mkdir(parents=True)
    _ = target.write_text("Vision\n")
    outside = tmp_path / "outside"
    outside.mkdir()
    (outside / "vision.md").symlink_to(target)
    (root / ".claude").mkdir()
    (root / ".claude/rules").symlink_to(outside)

    assert load_rules(root, None) == NONE


def test_no_rule_loads_when_the_root_is_home(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    _ = rule(tmp_path, "always.md", "Always\n")
    monkeypatch.setenv("HOME", str(tmp_path))

    assert load_rules(tmp_path, "x.py") == NONE


def test_a_rule_that_cannot_be_read_is_reported(tmp_path: Path) -> None:
    path = rule(tmp_path, "secret.md", "Hidden\n")
    loaded = rule(tmp_path, "open.md", "Open\n")
    path.chmod(0)

    assert load_rules(tmp_path, None) == Loaded(
        [Rule(loaded, "Open\n")], [ReadFailure(path, "Permission denied")]
    )


segments = st.lists(st.sampled_from(["a", "b.py", "..", ".", ""]), max_size=6)
ROOT = Path("/work/repo")


@given(segments, st.booleans())
def test_a_touched_path_never_leaves_the_root(
    parts: list[str],
    absolute: bool,  # noqa: FBT001
) -> None:
    file_path = "/".join([str(ROOT), *parts] if absolute else parts)

    for path in touched_path(ROOT, file_path):
        assert not path.is_absolute()
        assert ".." not in path.parts
        assert path != PurePosixPath()


plain = st.lists(st.sampled_from(["a", "b.py", "c"]), min_size=1, max_size=4)


@given(plain, st.booleans())
def test_a_plain_path_inside_the_root_is_touched_as_written(
    parts: list[str],
    absolute: bool,  # noqa: FBT001
) -> None:
    relative = "/".join(parts)
    file_path = str(ROOT / relative) if absolute else relative

    assert touched_path(ROOT, file_path) == [PurePosixPath(relative)]


@given(st.text(alphabet="ab*?./{,}", min_size=1), plain)
def test_a_pathed_rule_loads_iff_its_glob_matches_the_touched_path(
    glob: str, parts: list[str]
) -> None:
    touched = "/".join(parts)
    with tempfile.TemporaryDirectory() as folder:
        root = Path(folder)
        _ = rule(root, "r.md", f'---\npaths:\n  - "{glob}"\n---\nR\n')

        loaded = load_rules(root, touched)

    assert bool(loaded.rules) == matches(glob, touched)


@pytest.mark.parametrize(
    ("pattern", "path", "hit"),
    [
        # The docs' table (code.claude.com memory.md, "Path-specific rules").
        ("**/*.ts", "a/b/c.ts", True),
        ("**/*.ts", "c.ts", True),
        ("src/**/*", "src/a/b.ts", True),
        ("src/**/*", "lib/src/a.ts", False),
        ("*.md", "a/b/c.md", True),
        ("*.md", "c.md", True),
        ("/*.md", "c.md", True),
        ("/*.md", "a/c.md", False),
        ("src/components/*.tsx", "src/components/a.tsx", True),
        ("src/components/*.tsx", "src/components/x/a.tsx", False),
        ("src/components/*.tsx", "app/src/components/a.tsx", False),
        # Braces, escapes and brackets.
        ("src/**/*.{ts,tsx}", "src/a/b.tsx", True),
        ("src/**/*.{ts,tsx}", "src/a/b.js", False),
        ("{a,b}/{c,d}/*.ts", "b/d/x.ts", True),
        ("{a}/x", "{a}/x", True),
        ("x.{ts", "x.{ts", True),
        ("photos \\[2024/**", "photos [2024/x", True),
        ("photos [2024/**", "photos [2024/x", False),
        ("[ab].md", "b.md", True),
        ("", "a", False),
        # This repo's rule kinds.
        ("programs/**", "programs/x/default.nix", True),
        ("programs/**", "modules2/programs/x", False),
        ("programs/**", "programsx/a", False),
        ("Justfile", "Justfile", True),
        ("Justfile", "Justfile.bak", False),
        ("docs/adr/0009-*", "docs/adr/0009-foo.md", True),
        ("docs/adr/0009-*", "docs/adr/0010-foo.md", False),
        ("modules/home/claude*", "modules/home/claude-code.nix", True),
        ("modules/home/claude*", "modules/home/claude/x.nix", False),
        ("**/*.hs", "Main.hs", True),
        ("**/*.hs", "a.hs.md", False),
        (".github/dependabot.yml", ".github/dependabot.yaml", False),
    ],
)
def test_a_rule_glob_matches_as_claude_code_documents(
    pattern: str,
    path: str,
    hit: bool,  # noqa: FBT001
) -> None:
    assert matches(pattern, path) == hit


names = st.text(alphabet="ab.", min_size=1).filter(lambda s: s not in {".", ".."})


@given(st.text(alphabet="ab*?.[]!{,}", min_size=1), st.lists(names, min_size=1), names)
def test_a_slash_free_glob_matches_at_any_depth(
    pattern: str, dirs: list[str], name: str
) -> None:
    assert matches(pattern, "/".join([*dirs, name])) == matches(pattern, name)


@given(
    st.text(alphabet="ab*?.[]!", min_size=1).filter(lambda p: "**" not in p),
    st.lists(names, min_size=1),
    names,
)
def test_a_leading_slash_anchors_a_glob_at_the_root(
    pattern: str, dirs: list[str], name: str
) -> None:
    assert not matches(f"/{pattern}", "/".join([*dirs, name]))


@pytest.mark.parametrize(
    ("text", "paths"),
    [
        # The shape of this repo's .claude/rules/agents-vision.md.
        (
            "\n".join(
                [
                    "---",
                    "# Loaded in full.",
                    "# guards that.",
                    "paths:",
                    '  - "programs/agents/**"',
                    '  - "adapters/agents.nix"',
                    "---",
                    "# Vision",
                ]
            ),
            ["programs/agents/**", "adapters/agents.nix"],
        ),
        ("---\ndescription: x\npaths:\n- a\n- 'b' # c\nother: y\n---\n", ["a", "b"]),
        ("---\npaths: src/*.{ts,tsx}, lib/**\n---\n", ["src/*.{ts,tsx}", "lib/**"]),
        ("# no frontmatter\npaths:\n  - a\n", None),
        ("---\npaths:\n---\n", None),
        ("---\npaths:\n  - a\n", None),
        ("---\ndescription: x\n---\n", None),
    ],
)
def test_front_list_reads_a_yaml_list_or_comma_string_else_none(
    text: str, paths: list[str] | None
) -> None:
    assert front_list(front_matter(text), "paths") == paths


globs = st.lists(st.text(alphabet="abz/*._-[]!", min_size=1), min_size=1)


@given(globs, st.data())
def test_paths_written_as_a_yaml_block_list_parse_back(
    paths: list[str], data: st.DataObject
) -> None:
    lines: list[str] = []
    for path in paths:
        if data.draw(st.booleans()):
            lines.append("  # a comment")
        quote = data.draw(st.sampled_from(['"', "'", ""]))
        lines.append(f"  - {quote}{path}{quote}")

    text = "\n".join(["---", "paths:", *lines, "---", "body"])

    assert front_list(front_matter(text), "paths") == paths


@given(globs)
def test_paths_written_as_a_comma_string_parse_back(paths: list[str]) -> None:
    text = f"---\npaths: {', '.join(paths)}\n---\n"

    assert front_list(front_matter(text), "paths") == paths
