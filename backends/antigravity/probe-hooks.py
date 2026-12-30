"""checks.probe-antigravity-hooks: the pinned agy's hook contract, as
checks.probe-agents-hooks is Claude Code's. check-probe-hooks.sh runs the real
agy offline against the scripted model, with a tap on its hook translator. This
then asserts on what the run left:

- every event of the hook vocabulary reaches the kernel, but those agy has no
  source for (UNSUPPORTED), and none of those does;
- differential: the usage rows the kernel got are the answers in agy's own
  transcripts, each in its own conversation with the same tokens. The
  transcripts are read here apart from hooks/agy_transcript.py, which made the
  rows.

    probe-hooks.py <hooks.tap> <agy's state folder> <events>   exit 1 on a failure

<hooks.tap> has a line per command the translator ran, {command, input}: its
argv and its stdin. <events> is the vocabulary's events, a JSON list.

The parts that read the tap are copied from backends/opencode/probe-hooks.py, as
a backend may not import another.
"""

import json
import sys
from pathlib import Path
from typing import NamedTuple, NoReturn, cast

# What `json.loads` can return, spelled out because typeshed says Any.
type Json = None | bool | int | float | str | list[Json] | dict[str, Json]
type Payload = dict[str, Json]

# agy 1.6.5 has no event for the end of a session.
UNSUPPORTED = frozenset({"sessionEnded"})


class Usage(NamedTuple):
    """One model answer's tokens, in the conversation of this transcript."""

    transcript: str
    answer: str
    fresh_input: int
    cached_input: int
    output: int


def main(args: list[str]) -> None:
    match args:
        case [tap, agy_state, events]:
            hooks = kernel_hooks(Path(tap))
            check_events(hooks, set(texts(parsed(events))))
            check_usage(hooks, Path(agy_state))
        case _:
            sys.exit(__doc__)


def check_events(hooks: list[Payload], vocabulary: set[str]) -> None:
    seen = {text(event["event"]) for event in hooks}
    expected = vocabulary - UNSUPPORTED
    if seen != expected:
        fail(
            f"the kernel saw {sorted(seen)}, not the vocabulary less {sorted(UNSUPPORTED)}: missing {sorted(expected - seen)}, unexpected {sorted(seen - expected)}"
        )


def check_usage(hooks: list[Payload], agy_state: Path) -> None:
    # An agent that stops twice sends its rows again, which the kernel keeps
    # once. So the same row twice is one, and two that differ are two.
    told = sorted({row for event in hooks for row in told_usage(event)})
    stored = sorted(
        row
        for transcript in agy_state.rglob("transcript_full.jsonl")
        for row in stored_usage(transcript)
    )
    if not stored:
        fail(f"no transcript in {agy_state} holds an answer")
    if told != stored:
        fail(
            f"the usage rows are not the transcripts' answers: rows {told}, answers {stored}"
        )


def told_usage(event: Payload) -> list[Usage]:
    if event["event"] != "agentStop":
        return []
    transcript = str(Path(text(event["transcript_path"])).resolve())
    return [
        Usage(
            transcript,
            text(row["request_id"]),
            count(row["input_tokens"]),
            count(row["cache_read_input_tokens"]),
            count(row["output_tokens"]),
        )
        for row in payloads(event["requests"])
    ]


def stored_usage(transcript: Path) -> list[Usage]:
    rows = [payload(parsed(line)) for line in transcript.read_text().splitlines()]
    return [
        Usage(
            str(transcript.resolve()),
            text(row["response_id"]),
            count(row["input_tokens"]),
            count(row["cache_read_tokens"]),
            count(row["output_tokens"]),
        )
        for row in rows
        if "input_tokens" in row
    ]


def kernel_hooks(tap: Path) -> list[Payload]:
    """The event of each hook of the kernel's that ran, `state-hook <hook>`."""
    events: list[Payload] = []
    for line in tap.read_text().splitlines():
        match parsed(line):
            case {"command": [str(program), str()], "input": str(event)} if (
                program.endswith("/state-hook")
            ):
                events.append(payload(parsed(event)))
            case {"command": [str(), *_]}:
                pass  # another command than the kernel's
            case run:
                raise TypeError(f"a tap line names no command: {run}")
    return events


def parsed(line: str) -> Json:
    return cast("Json", json.loads(line))


def payloads(value: Json) -> list[Payload]:
    match value:
        case list():
            return [payload(item) for item in value]
        case _:
            raise TypeError(f"not a list: {value}")


def payload(value: Json) -> Payload:
    match value:
        case dict():
            return value
        case _:
            raise TypeError(f"not an object: {value}")


def texts(value: Json) -> list[str]:
    match value:
        case list():
            return [text(item) for item in value]
        case _:
            raise TypeError(f"not a list: {value}")


def text(value: Json) -> str:
    match value:
        case str():
            return value
        case _:
            raise TypeError(f"not a string: {value}")


def count(value: Json) -> int:
    match value:
        case int() if not isinstance(value, bool):
            return value
        case _:
            raise TypeError(f"not a count: {value}")


def fail(message: str) -> NoReturn:
    sys.exit(f"antigravity-scripted-check: {message}")


if __name__ == "__main__":
    main(sys.argv[1:])
