"""What the probes and the capture share about driving the real `claude`: its
version, one `claude -p` run, its offline setup, and the recording hook it
calls."""

import json
import os
import shlex
import subprocess
from collections.abc import Callable
from pathlib import Path
from typing import cast

from model import Json, Payload

# One prompt in auto mode, not a bypass: Claude Code 2.1.314 offers a subagent
# SubagentHandback only there. Its classifier is asked about the calls no rule
# allows, and model.py answers it.
AUTO_MODE_RUN = ("-p", "--output-format", "json", "--permission-mode", "auto")

# What an offline run's argv starts with: its clock starts at this date, one
# before CLAUDE_CODE_AUTO_MODE_SERVER=0 ends (offline_env). Never for the live
# probe, which talks to the real API.
PINNED_CLOCK = ("faketime", "-f", "@2026-12-28 12:00:00")


# Where the recording hook appends each payload: the settings name no path,
# as Nix writes them before any run has a directory.
HOOK_LOG = "PROBE_HOOK_LOG"


class ClaudeFailedError(Exception):
    def __init__(self, argv: list[str], code: int, stdout: str, stderr: str) -> None:
        # Behind a pinned clock, still the client and its first argument.
        started = shlex.join(argv[: len(PINNED_CLOCK) + 2])
        super().__init__(f"`{started} ...` exited {code}:\n{stdout}\n{stderr}")
        self.stderr: str = stderr


def claude_version() -> str:
    result = subprocess.run(
        ["claude", "--version"], capture_output=True, text=True, check=True
    )
    return result.stdout.split()[0]


def claude(argv: list[str], repo: Path, env: dict[str, str], timeout: int) -> str:
    """Runs one `claude -p` and returns its session id."""
    result = subprocess.run(
        argv,
        cwd=repo,
        env=env,
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=timeout,
        check=False,
    )
    output = cast("Json", json.loads(result.stdout or "null"))
    match result.returncode, output:
        case 0, {"session_id": str(session), "is_error": False}:
            return session
        case code, _:
            raise ClaudeFailedError(argv, code, result.stdout, result.stderr)


def offline_env(port: int, home: Path) -> dict[str, str]:
    """The env of a `claude` that talks only to the mock on `port` of 127.0.0.1."""
    return {
        "PATH": os.environ["PATH"],
        "HOME": str(home),
        "ANTHROPIC_BASE_URL": f"http://127.0.0.1:{port}",
        "ANTHROPIC_API_KEY": "probe-dummy-key",
        # Telemetry is still exported with it (2.1.348). Without it
        # auto mode leaves the spawns unchecked and the run fails.
        "CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC": "1",
        # The local classifier, not the server's review, which the mock
        # cannot answer: its result schema is undocumented. The mock runs'
        # alone, never shipped. From 2027-02-16 18:00 UTC Claude Code ignores
        # it and refuses every spawn, so these runs start with PINNED_CLOCK. A
        # client that drops the local classifier needs another way:
        # https://code.claude.com/docs/en/auto-mode-classifier-billing.md#when-the-fallback-ends
        "CLAUDE_CODE_AUTO_MODE_SERVER": "0",
        # One clock for the client and its hooks: without it faketime starts
        # each child process at the pinned date again.
        "FAKETIME_DONT_RESET": "1",
    }


def read_jsonl(path: Path) -> list[Payload]:
    lines = path.read_text().splitlines() if path.exists() else []
    return [cast("Payload", json.loads(line)) for line in lines]


def hook(log: Path, stdin: str, respond: Callable[[Payload], Json]) -> int:
    """The recording hook: logs the payload with the directory the hook ran
    in, and prints what `respond` answers it."""
    payload = cast("Payload", json.loads(stdin))
    with log.open("a") as out:
        _ = out.write(json.dumps({"pwd": str(Path.cwd()), **payload}) + "\n")
    print(json.dumps(respond(payload)))
    return 0
