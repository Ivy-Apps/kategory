"""Black-box tests for the check of the six blocks, run by `python-tests`.

Each test hands `findings` a text and asserts the lines a writer sees. The
command line tests run the script as a bare-python subprocess, as the skill does.
"""

from __future__ import annotations

import os
import re
import subprocess
from pathlib import Path

import pytest
from blocks import findings
from hypothesis import given
from hypothesis import strategies as st

SCRIPT = Path(__file__).with_name("blocks.py")
SKILL = SCRIPT.parent.with_name("SKILL.md")
# Bare python, so an import outside the stdlib fails here as it would when deployed.
PYTHON = os.environ["STDLIB_PYTHON"]

HEADINGS = (
    "## 🎯 What",
    "## 🧭 Approach",
    "## 🔴 Risks",
    "## ✅ Key acceptance criteria",
    "## ⚖️ Trade-offs",
    "## 🕳️ Known gaps",
)

# Lines with no heading, tag or fence in them.
plain_lines = st.lists(
    st.from_regex(r"[A-Za-z0-9 *|-]{0,20}", fullmatch=True), max_size=4
)
code_lines = st.lists(st.sampled_from([*HEADINGS, "", "x = 1", "``", "~~"]), max_size=8)


def lines(*rows: str) -> str:
    return "\n".join(rows) + "\n"


def test_missing_block_is_named() -> None:
    text = lines(*HEADINGS[:2], *HEADINGS[3:])

    assert findings("plan.md", text) == ["plan.md: Risks is missing"]


def test_doubled_block_is_named_at_its_second_line() -> None:
    text = lines(*HEADINGS, "None", "## 🔴 Risks")

    assert findings("plan.md", text) == ["plan.md:8: Risks is doubled"]


def test_block_after_a_later_one_is_out_of_order() -> None:
    text = lines(*HEADINGS[:2], *HEADINGS[3:], "## 🔴 Risks")

    assert findings("plan.md", text) == ["plan.md:6: Risks is out of order"]


def test_summary_names_a_collapsed_block() -> None:
    text = lines(
        *HEADINGS[:4],
        "<details><summary>⚖️ Trade-offs</summary>",
        "",
        "None",
        "",
        "</details>",
        "<details>",
        "<summary>🕳️ Known gaps</summary>",
        "</details>",
    )

    assert findings("body.md", text) == []


def test_name_without_its_emoji_counts() -> None:
    text = lines(*HEADINGS[:2], "## Risks", *HEADINGS[3:])

    assert findings("plan.md", text) == []


def test_full_criteria_list_is_not_the_key_criteria() -> None:
    full = "<details><summary>Acceptance criteria</summary>"

    beside = findings("body.md", lines(*HEADINGS, full))
    instead = findings("body.md", lines(*HEADINGS[:3], full, *HEADINGS[4:]))

    assert beside == []
    assert instead == ["body.md: Key acceptance criteria is missing"]


@pytest.mark.parametrize(
    ("opening", "inner", "closing"),
    [
        ("````markdown", "```", "````"),
        ("~~~", "```", "~~~~"),
        ("```", "~~~", "```"),
        ("```", "- ```", "```"),
        ("```", "    ```", "```"),
    ],
)
def test_fence_closes_only_on_its_own_kind_length_and_place(
    opening: str, inner: str, closing: str
) -> None:
    text = lines(*HEADINGS[:5], opening, inner, HEADINGS[5], closing)

    assert findings("plan.md", text) == ["plan.md: Known gaps is missing"]


def test_text_after_a_closed_fence_counts() -> None:
    text = lines(*HEADINGS[:5], "~~~", "```", "~~~~", HEADINGS[5])

    assert findings("plan.md", text) == []


def test_fence_on_a_list_marker_line_is_code_until_it_closes() -> None:
    code = ["- ```markdown", "  ## 🔴 Risks", "  ```"]

    assert findings("plan.md", lines(*HEADINGS[:2], *code, *HEADINGS[2:])) == []


@given(
    order=st.permutations(HEADINGS).filter(lambda order: tuple(order) != HEADINGS),
)
def test_any_other_order_fails(order: list[str]) -> None:
    assert findings("plan.md", lines(*order))


@given(between=st.lists(plain_lines, min_size=6, max_size=6))
def test_the_right_order_passes_with_any_text_between(between: list[list[str]]) -> None:
    rows = [
        row
        for heading, text in zip(HEADINGS, between, strict=True)
        for row in (heading, *text)
    ]

    assert findings("plan.md", lines(*rows)) == []


@given(
    kept=st.lists(st.sampled_from(HEADINGS), max_size=8),
    code=code_lines,
    fence=st.sampled_from(["```", "````", "~~~"]),
    marker=st.sampled_from(["", "- ", "1. ", "  * ", "- 10) ", "     "]),
)
def test_code_in_a_closed_fence_never_changes_the_result(
    kept: list[str], code: list[str], fence: str, marker: str
) -> None:
    indent = " " * len(marker)
    fenced = [marker + fence, *(indent + row for row in code), indent + fence]
    blank = [""] * len(fenced)

    assert findings("plan.md", lines(*fenced, *kept)) == findings(
        "plan.md", lines(*blank, *kept)
    )


def test_both_samples_of_the_skill_pass() -> None:
    samples: list[str] = re.findall(
        r"^````markdown\n(.*?)^````$",
        SKILL.read_text(encoding="utf-8"),
        re.DOTALL | re.MULTILINE,
    )

    assert [findings("sample.md", sample) for sample in samples] == [[], []]


def run(*args: str | Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [PYTHON, "-I", str(SCRIPT), *map(str, args)],
        capture_output=True,
        text=True,
        check=False,
    )


def test_script_is_silent_and_exits_0_on_a_good_file(tmp_path: Path) -> None:
    file = tmp_path / "plan.md"
    text = lines(*HEADINGS[:2], "- ```sh", "  just check", "  ```", *HEADINGS[2:])
    _ = file.write_text(text, encoding="utf-8")

    done = run(file)

    assert (done.returncode, done.stdout, done.stderr) == (0, "", "")


def test_script_prints_findings_and_exits_1(tmp_path: Path) -> None:
    file = tmp_path / "plan.md"
    _ = file.write_text(lines(*HEADINGS[1:]), encoding="utf-8")

    done = run(file)

    assert (done.returncode, done.stdout) == (1, f"{file}: What is missing\n")


def test_script_exits_2_on_a_file_it_cannot_read(tmp_path: Path) -> None:
    binary = tmp_path / "binary.md"
    _ = binary.write_bytes(b"\xff\xfe\xff")

    for done in (run(tmp_path / "absent.md"), run(binary)):
        assert (done.returncode, done.stdout) == (2, "")
        assert "cannot read" in done.stderr


def test_script_exits_2_on_a_wrong_call() -> None:
    done = run()

    assert (done.returncode, done.stdout) == (2, "")
    assert "usage" in done.stderr
