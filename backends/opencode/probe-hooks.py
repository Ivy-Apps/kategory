"""checks.probe-opencode-hooks: the pinned OpenCode's hook contract, as
checks.probe-agents-hooks is Claude Code's. default.nix runs
opencode-kategory-review, the real binary, offline against the scripted model
(scripted-model.py) on `script`'s turns: the lead spawns a reviewer, which runs
a shell call, makes one the wait guard denies and hands back, and a second one,
whose first request fails; then the lead prints its final text. `check` then
asserts:

- every event of the hook vocabulary reaches the kernel, but those it cannot
  see here (UNSUPPORTED), and none of those does;
- each assistant message OpenCode stored that made a model call lands one
  plugin usage row, keyed by its id;
- differential: each session's rows sum to the tokens OpenCode itself stored
  for it in `session_v2`, the table pr-review's "Cost per agent" reads.

check-headless.sh holds the rows' counts to the scripted ones. This probe
keeps no snapshot: what it holds is the vocabulary, not OpenCode's own
payloads.

    probe-hooks.py script <lead-model> <worker-model>  print the scripted model's script
    probe-hooks.py check <hooks.tap> <opencode.db> <events>  assert, exit 1 on a failure

<events> is the vocabulary's events, a JSON list. Its failures print as
headless-prelude.sh's `fail` does.
"""

import json
import sqlite3
import sys
from collections.abc import Iterable
from pathlib import Path
from typing import NoReturn, cast

# What `json.loads` can return, spelled out because typeshed says Any.
type Json = None | bool | int | float | str | list[Json] | dict[str, Json]
type Payload = dict[str, Json]
# A request's or a session's tokens, one count per KINDS field, in its order.
type Tokens = tuple[int, ...]

# The events the kernel never sees here: OpenCode 2.5.1 has no source for
# them, as the plugin's known gaps say.
UNSUPPORTED = ["promptExpansion", "sessionEnded"]

# A usage row's token fields, in the order of session_v2's columns below.
KINDS = (
    "input_tokens",
    "cache_read_input_tokens",
    "cache_write_input_tokens",
    "output_tokens",
    "reasoning_output_tokens",
)


def main(args: list[str]) -> None:
    match args:
        case ["script", lead, worker]:
            print(json.dumps(script(lead, worker)))
        case ["check", tap, db, events]:
            check(Path(tap), Path(db), texts(cast("Json", json.loads(events))))
        case _:
            sys.exit(__doc__)


def script(lead: str, worker: str) -> Json:
    return {
        "agents": [
            {
                "model": lead,
                "match": "",
                "turns": [
                    subagent("the scripted review", "Run the scripted command."),
                    subagent("the failing review", "Fail at once."),
                    {"text": "PROBE-DONE"},
                ],
            },
            {
                "model": worker,
                "match": "Fail at once.",
                "turns": [{"fail": "the scripted reviewer fails"}],
            },
            {
                "model": worker,
                "match": "",
                "turns": [
                    {
                        "tool": "shell",
                        "args": {
                            "command": "echo probe",
                            "description": "the scripted command",
                        },
                    },
                    # Denied by wait-guard, so the kernel sees a toolDenied.
                    {
                        "tool": "shell",
                        "args": {
                            "command": "sleep 60",
                            "description": "the denied wait",
                        },
                    },
                    {"text": "The scripted command ran."},
                ],
            },
        ]
    }


def subagent(description: str, prompt: str) -> Payload:
    return {
        "tool": "subagent",
        "args": {"description": description, "prompt": prompt, "agent": "reviewer"},
    }


def check(tap: Path, db: Path, events: list[str]) -> None:
    hooks = kernel_hooks(tap)

    # Every event: the kernel's hooks, whichever one each event reached.
    seen = sorted({text(event["event"]) for _, event in hooks})
    if seen != sorted(e for e in events if e not in UNSUPPORTED):
        fail(
            f"the kernel saw {compact(seen)}, not the vocabulary {compact(events)} less {compact(UNSUPPORTED)}"
        )

    # Usage: every row the stops carried. A lead that goes idle twice sends its
    # rows again, which the kernel keeps once: a row sent twice must be the same.
    rows = unique(
        row
        for hook, event in hooks
        if hook == "stop" and event["event"] == "agentStop"
        for row in payloads(event["requests"])
    )
    ids = [text(row["request_id"]) for row in rows]
    if len(ids) != len(set(ids)):
        fail(f"a message's rows differ: {compact(rows)}")

    with sqlite3.connect(db) as connection:
        # The messages OpenCode stored that made a model call: an assistant
        # message with tokens and an end. The failed reviewer's 400 is none.
        calls = dict(
            cast(
                "list[tuple[str, str]]",
                connection.execute(
                    """SELECT id, session_id FROM session_message WHERE type = 'assistant'
                    AND json_extract(data, '$.tokens') IS NOT NULL AND json_extract(data, '$.time.completed') IS NOT NULL"""
                ).fetchall(),
            )
        )
        sessions = cast(
            "list[tuple[str, str | None, int, int, int, int, int]]",
            connection.execute(
                """SELECT id, parent_id, tokens_input, tokens_cache_read, tokens_cache_write,
                tokens_output, tokens_reasoning FROM session_v2"""
            ).fetchall(),
        )
    if not calls or sorted(ids) != sorted(calls):
        fail(
            f"the rows are not one per assistant message: rows {compact(rows)}, messages {compact(calls)}"
        )

    # Differential: each session's rows, by kind, against session_v2's totals.
    # A root session's also holds its title request's, which no plugin sees (a
    # known gap): one scripted request's counts more. Every scripted request
    # counts the same, so any row stands for it.
    title = kinds(rows[0])
    for session, parent, *stored in sessions:
        total = title if parent is None else (0,) * len(KINDS)
        for row in rows:
            if calls[text(row["request_id"])] == session:
                total = tuple(map(sum, zip(total, kinds(row), strict=True)))
        if total != tuple(stored):
            fail(
                f"the rows do not sum to session_v2's tokens: rows {compact(rows)}, messages {compact(calls)}, sessions {compact(sessions)}"
            )


def kernel_hooks(tap: Path) -> list[tuple[str, Payload]]:
    """Each hook the adapter ran of the kernel's, `state-hook <hook>`, with the
    event it sent, from the tap headless-prelude.sh sets: a line per command
    the adapter ran, with its argv and its stdin."""
    hooks: list[tuple[str, Payload]] = []
    for line in tap.read_text().splitlines():
        match cast("Json", json.loads(line)):
            case {"command": [str(program), str(hook)], "input": str(event)} if (
                program.endswith("/state-hook")
            ):
                hooks.append((hook, payload(cast("Json", json.loads(event)))))
            case {"command": [str(), *_]}:
                pass  # another command than the kernel's
            case run:
                raise TypeError(f"a tap line names no command: {compact(run)}")
    return hooks


def unique(rows: Iterable[Payload]) -> list[Payload]:
    """The rows, each once, in a stable order."""
    by_text = {json.dumps(row, sort_keys=True): row for row in rows}
    return [by_text[text] for text in sorted(by_text)]


def kinds(row: Payload) -> Tokens:
    return tuple(count(row[field]) for field in KINDS)


def payloads(value: Json) -> list[Payload]:
    match value:
        case list():
            return [payload(item) for item in value]
        case _:
            raise TypeError(f"not a list: {compact(value)}")


def payload(value: Json) -> Payload:
    match value:
        case dict():
            return value
        case _:
            raise TypeError(f"not an object: {compact(value)}")


def texts(value: Json) -> list[str]:
    match value:
        case list():
            return [text(item) for item in value]
        case _:
            raise TypeError(f"not a list: {compact(value)}")


def text(value: Json) -> str:
    match value:
        case str():
            return value
        case _:
            raise TypeError(f"not a string: {compact(value)}")


def count(value: Json) -> int:
    match value:
        case int() if not isinstance(value, bool):
            return value
        case _:
            raise TypeError(f"not a count: {compact(value)}")


def compact(value: object) -> str:
    return json.dumps(value, separators=(",", ":"))


def fail(message: str) -> NoReturn:
    sys.exit(f"opencode-headless-check: {message}")


if __name__ == "__main__":
    main(sys.argv[1:])
