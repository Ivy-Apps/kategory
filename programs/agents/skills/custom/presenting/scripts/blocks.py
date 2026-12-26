#!/usr/bin/env python3
"""Check that a text holds the six blocks of the presentation format, in order.

Prints one line per block that is missing, doubled or out of order, as
`<file>:<line>: Risks is doubled` or `<file>: Risks is missing`. Exits 0 when
all is well, 1 on a finding, and 2 on a wrong call or a file it cannot read.
Standard library only.

Usage: blocks.py <file.md>

A block's name is a whole heading or a whole one-line `<summary>`, its emoji
dropped, so "Acceptance criteria" is not "Key acceptance criteria". A name in
a fenced code block is text.
"""

from __future__ import annotations

import re
import sys
from pathlib import Path
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from collections.abc import Iterator

BLOCKS = (
    "What",
    "Approach",
    "Risks",
    "Key acceptance criteria",
    "Trade-offs",
    "Known gaps",
)

# CommonMark 0.31.2, 4.5: up to three spaces, then three or more backticks or
# tildes. A backtick in the rest of a backtick line makes it a code span.
FENCE = re.compile(r" {0,3}(?P<run>`{3,}(?!.*`)|~{3,})(?P<info>.*)")
# A heading, or a summary that opens its line, bare or right after <details>.
TITLE = re.compile(
    r"""
    [ ]{0,3}[#]{1,6}\s+(?P<heading>.+?)(?:\s+[#]+)?\s*
    | \s*(?:<details[^>]*>\s*)?<summary>(?P<summary>.*?)</summary>.*
    """,
    re.IGNORECASE | re.VERBOSE,
)
EMOJI = re.compile(r"^[\W_]+")


def main(argv: list[str]) -> int:
    match argv:
        case [path]:
            try:
                text = Path(path).read_text(encoding="utf-8")
            except (OSError, UnicodeDecodeError) as error:
                print(f"blocks.py: cannot read {path}: {error}", file=sys.stderr)
                return 2
            found = findings(path, text)
            for finding in found:
                print(finding)
            return 1 if found else 0
        case _:
            print("usage: blocks.py <file.md>", file=sys.stderr)
            return 2


def findings(path: str, text: str) -> list[str]:
    """What is wrong with the blocks of `text`, one printed line each."""
    found: list[str] = []
    seen: list[int] = []
    for number, block in _blocks(text):
        rank = BLOCKS.index(block)
        if rank in seen:
            found.append(f"{path}:{number}: {block} is doubled")
        elif seen and rank < max(seen):
            found.append(f"{path}:{number}: {block} is out of order")
        seen.append(rank)
    missing = [block for rank, block in enumerate(BLOCKS) if rank not in seen]
    return found + [f"{path}: {block} is missing" for block in missing]


def _blocks(text: str) -> Iterator[tuple[int, str]]:
    """Each block name with its line number, in the order they appear."""
    for number, line in _prose(text):
        title = TITLE.fullmatch(line)
        if title is None:
            continue
        name = EMOJI.sub("", title["heading"] or title["summary"] or "").strip()
        if name in BLOCKS:
            yield number, name


def _prose(text: str) -> Iterator[tuple[int, str]]:
    """The numbered lines outside fenced code. An unclosed fence runs to the end."""
    fence = ""
    for number, line in enumerate(text.splitlines(), start=1):
        match FENCE.fullmatch(line):
            case None if not fence:
                yield number, line
            case None:
                pass
            case mark if not fence:
                fence = mark["run"]
            case mark if mark["run"].startswith(fence) and not mark["info"].strip():
                fence = ""
            case _:
                pass


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
