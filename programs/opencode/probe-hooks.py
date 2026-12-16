"""checks.probe-opencode-hooks: the pinned OpenCode's hook contract, as
checks.probe-agents-hooks is Claude Code's. default.nix runs
opencode-kategory-review, the real binary, offline against the scripted model
(scripted-model.py) on `script`'s turns: the lead spawns a reviewer, which runs
a shell call and hands back, and a second one, whose first request fails; then
the lead prints its final text. `check` then asserts:

- every event of the hook vocabulary reaches the kernel, but those OpenCode
  cannot send (UNSUPPORTED), and none of those does;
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
from typing import Any, NoReturn

type Json = Any
type Row = dict[str, Json]

# The events OpenCode 2.5.1 has no source for, as the plugin's known gaps say.
UNSUPPORTED = ["promptExpansion", "sessionEnded"]

# A usage row's token fields, by the name session_v2's columns take below.
KINDS = {
    "input": "input_tokens",
    "cache_read": "cache_read_input_tokens",
    "cache_write": "cache_write_input_tokens",
    "output": "output_tokens",
    "reasoning": "reasoning_output_tokens",
}


def main(args: list[str]) -> None:
    match args:
        case ["script", lead, worker]:
            print(json.dumps(script(lead, worker)))
        case ["check", tap, db, events]:
            check(Path(tap), Path(db), json.loads(events))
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
                    {"text": "The scripted command ran."},
                ],
            },
        ]
    }


def subagent(description: str, prompt: str) -> Json:
    return {
        "tool": "subagent",
        "args": {"description": description, "prompt": prompt, "agent": "reviewer"},
    }


def check(tap: Path, db: Path, events: list[str]) -> None:
    hooks = kernel_hooks(tap)

    # Every event: the kernel's hooks, whichever one each event reached.
    seen = sorted({event["event"] for _, event in hooks})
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
        for row in event["requests"]
    )
    ids = [row["request_id"] for row in rows]
    if len(ids) != len(set(ids)):
        fail(f"a message's rows differ: {compact(rows)}")

    with sqlite3.connect(db) as connection:
        connection.row_factory = sqlite3.Row
        # The messages OpenCode stored that made a model call: an assistant
        # message with tokens and an end. The failed reviewer's 400 is none.
        calls = query(
            connection,
            """SELECT id, session_id FROM session_message WHERE type = 'assistant'
            AND json_extract(data, '$.tokens') IS NOT NULL AND json_extract(data, '$.time.completed') IS NOT NULL""",
        )
        sessions = query(
            connection,
            """SELECT id, parent_id, tokens_input AS input, tokens_cache_read AS cache_read,
            tokens_cache_write AS cache_write, tokens_output AS output, tokens_reasoning AS reasoning
            FROM session_v2""",
        )
    if not calls or sorted(ids) != sorted(call["id"] for call in calls):
        fail(
            f"the rows are not one per assistant message: rows {compact(rows)}, messages {compact(calls)}"
        )

    # Differential: each session's rows, by kind, against session_v2's totals.
    # A root session's also holds its title request's, which no plugin sees (a
    # known gap): one scripted request's counts more. Every scripted request
    # counts the same, so any row stands for it.
    session_of = {call["id"]: call["session_id"] for call in calls}
    title = kinds(rows[0])
    for session in sessions:
        total = title if session["parent_id"] is None else dict.fromkeys(KINDS, 0)
        for row in rows:
            if session_of[row["request_id"]] == session["id"]:
                total = {
                    kind: total[kind] + count for kind, count in kinds(row).items()
                }
        if total != {kind: session[kind] for kind in KINDS}:
            fail(
                f"the rows do not sum to session_v2's tokens: rows {compact(rows)}, "
                f"messages {compact(calls)}, sessions {compact(sessions)}"
            )


def kernel_hooks(tap: Path) -> list[tuple[str, Row]]:
    """Each hook the adapter ran of the kernel's, `state-hook <hook>`, with the
    event it sent, from the tap headless-prelude.sh sets."""
    runs = [json.loads(line) for line in tap.read_text().splitlines()]
    return [
        (run["command"][1], json.loads(run["input"]))
        for run in runs
        if run["command"][0].endswith("/state-hook")
    ]


def unique(rows: Iterable[Row]) -> list[Row]:
    """The rows, each once, in a stable order."""
    by_text = {json.dumps(row, sort_keys=True): row for row in rows}
    return [by_text[text] for text in sorted(by_text)]


def query(connection: sqlite3.Connection, sql: str) -> list[Row]:
    return [dict(row) for row in connection.execute(sql)]


def kinds(row: Row) -> dict[str, int]:
    return {kind: row[field] for kind, field in KINDS.items()}


def compact(value: Json) -> str:
    return json.dumps(value, separators=(",", ":"))


def fail(message: str) -> NoReturn:
    sys.exit(f"opencode-headless-check: {message}")


if __name__ == "__main__":
    main(sys.argv[1:])
