"""`just probe-agents-hooks`: the Claude Code hook contract our hooks rely on,
snapshotted from the real `claude` client and compared to snapshot.json.

The flake check `probe-agents-hooks` runs it offline in the Nix sandbox
(default.nix): `claude -p` in a throwaway repo against model.py, a scripted
stand-in for the Messages API on 127.0.0.1, with a dummy key and its own
config dir: no login, no network, no cost, and the same turns every run. The
settings register the recording hook on every vocabulary event through the
shipped `withHooks`, so it sees each Claude event our hooks use, with the
shipped matchers and timeouts. It rewrites three inputs, and the mock sees
whether the rewrites reached the next turn. A scripted shell call fails, for
the PostToolUseFailure and its error's first line; a subagent the mock fails
ends in a StopFailure.

    probe.py record <settings.json> <out.json>  one offline run, as snapshot.json holds it
    probe.py compare <snapshot.json> <observed.json>  print the diff and the summary line
    probe.py --live                       the live probe, see live.py
    probe.py --record <out>               one live run as fixtures/live-run.json holds it
    probe.py hook                         the recording hook the offline run registers
    probe.py live-hook <log.jsonl>        the one the live run registers
"""

import difflib
import json
import os
import sys
import tempfile
from collections.abc import Iterable
from dataclasses import dataclass
from pathlib import Path
from typing import cast

import live
from client import ClaudeFailedError, claude, claude_version, hook, read_jsonl
from model import (
    FAILING_SUBAGENT_MARKER,
    FAILING_SUBAGENT_TYPE,
    HANDBACK_TAG,
    ORIGINAL_COMMAND,
    REWRITE_TAG,
    SPAWN_TAG,
    SUBAGENT_MARKER,
    SUBAGENT_TYPE,
    Json,
    Payload,
    serve,
)

# The speakers whose tools and witnesses are the contract; the classifier's
# and compactor's requests are the client's business.
CONVERSATIONS = ("lead", "subagent")
# A failed subagent's StopFailure hook runs while the lead goes on, so its
# line lands before or after the lead's PostToolUseFailure for the spawn
# (2.1.348): a race the record keeps out of the ordered events.
UNORDERED = ("StopFailure",)
# Each `claude -p` call takes about a second against the mock.
TIMEOUT_SECONDS = 120
# Where the recording hook appends each payload: the settings name no path,
# as Nix writes them before any run has a directory.
HOOK_LOG = "PROBE_HOOK_LOG"
# A project command, so the typed prompt fires UserPromptExpansion. No `!`
# line: Claude Code 2.1.346 `-p` exits 1 on one.
COMMAND = "probecmd"


@dataclass(frozen=True, slots=True)
class Logs:
    """What one probe run left: the repo it ran in, every hook payload, and
    what the mock saw of every request."""

    repo: Path
    hooks: list[Payload]
    requests: list[Payload]


class UnscriptedCallError(Exception):
    """Auto mode's classifier was asked about a call no script issued, and the
    mock blocked it: the client made a call the probe does not expect."""

    def __init__(self, calls: list[str]) -> None:
        super().__init__(
            "the mock's classifier blocked calls no script issued:\n" + "\n".join(calls)
        )


def main(argv: list[str]) -> int:  # noqa: PLR0911 - one return per mode
    match argv:
        case ["hook"]:
            return hook(Path(os.environ[HOOK_LOG]), sys.stdin.read(), rewrite)
        case ["live-hook", log]:
            return hook(Path(log), sys.stdin.read(), live.respond)
        case ["--live"]:
            return live.probe(claude_version(), live_hook())
        case ["--record", out]:
            return record_live(Path(out))
        case ["record", settings, out]:
            return record_offline(Path(settings), Path(out))
        case ["compare", snapshot, observed]:
            return compare(Path(snapshot), Path(observed))
        case _:
            print(__doc__, file=sys.stderr)
            return 2


def live_hook() -> list[str]:
    """The argv that runs `live.respond` on a payload, less the log path."""
    return [sys.executable, str(Path(__file__).resolve()), "live-hook"]


def record_live(out: Path) -> int:
    """Writes one live run as test_live.py reads it: its events, and its
    transcripts cut to the lines holding a probe marker or the deny reason."""
    with tempfile.TemporaryDirectory(prefix="probe-agents-hooks-live-") as work:
        events = live.run(Path(work), live_hook())
    transcripts = {
        path: "".join(
            line
            for line in text.splitlines(keepends=True)
            if live.CONTEXT_MARKER in line or live.DENY_REASON in line
        )
        for path, text in live.read_transcripts(events).items()
    }
    _ = out.write_text(
        json.dumps({"events": events, "transcripts": transcripts}, indent=2) + "\n"
    )
    return 0


def record_offline(settings: Path, out: Path) -> int:
    """Writes one offline run's record to `out`, or says FAIL with why."""
    with tempfile.TemporaryDirectory(prefix="probe-agents-hooks-") as work:
        try:
            observed = record(run(Path(work), settings))
        except (ClaudeFailedError, UnscriptedCallError) as error:
            print(error, file=sys.stderr)
            print(f"probe-agents-hooks: claude-code {claude_version()} FAIL")
            return 1
    _ = out.write_text(json.dumps(observed, indent=2) + "\n")
    return 0


def compare(snapshot: Path, observed: Path) -> int:
    differences = diff(
        cast("Json", json.loads(snapshot.read_text())),
        cast("Json", json.loads(observed.read_text())),
    )
    print("".join(differences), end="", file=sys.stderr)
    print(
        f"probe-agents-hooks: claude-code {claude_version()} {'FAIL' if differences else 'PASS'}"
    )
    return 1 if differences else 0


def diff(expected: Json, observed: Json) -> list[str]:
    """Empty when they agree, else one unified diff of the two snapshots."""
    return list(
        difflib.unified_diff(
            json.dumps(expected, indent=2).splitlines(keepends=True),
            json.dumps(observed, indent=2).splitlines(keepends=True),
            "snapshot.json",
            "observed",
        )
    )


def run(work: Path, settings: Path) -> Logs:
    repo, config, home = work / "repo", work / "config", work / "home"
    commands = repo / ".claude" / "commands"
    for directory in (repo / "sub", commands, config, home):
        directory.mkdir(parents=True)
    _ = (commands / f"{COMMAND}.md").write_text("Run the probe.\n")
    hooks_log, requests_log = work / "hooks.jsonl", work / "requests.jsonl"
    server = serve(requests_log)
    try:
        env = {
            "PATH": os.environ["PATH"],
            "HOME": str(home),
            "CLAUDE_CONFIG_DIR": str(config),
            "ANTHROPIC_BASE_URL": f"http://127.0.0.1:{server.server_address[1]}",
            "ANTHROPIC_API_KEY": "probe-dummy-key",
            "CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC": "1",
            # The local classifier, not the server's review, which the mock
            # cannot answer: its result schema is undocumented. The probe's
            # alone, never shipped. Claude Code says it stops working on
            # 2027-02-16.
            "CLAUDE_CODE_AUTO_MODE_SERVER": "0",
            HOOK_LOG: str(hooks_log),
        }
        # Auto mode, not a bypass: Claude Code 2.1.314 offers a subagent
        # SubagentHandback only there. Its classifier is asked about the calls
        # no rule below allows, and the mock allows only the scripted ones.
        base = ["claude", "-p", "--output-format", "json", "--permission-mode", "auto"]
        base += ["--setting-sources", "project", "--settings", str(settings)]
        session = claude(
            [
                *base,
                "--agents",
                json.dumps(PROBE_AGENTS),
                "--allowedTools",
                "Bash(echo *)",
                "Bash(cd *)",
                "Bash(pwd)",
                "--",
                f"/{COMMAND}",
            ],
            repo,
            env,
            TIMEOUT_SECONDS,
        )
        _ = claude([*base, "--resume", session, "/compact"], repo, env, TIMEOUT_SECONDS)
    finally:
        server.shutdown()
        # Even when `claude` failed: a blocked call likely made it fail, and
        # naming the call is the clearer report.
        refuse_blocked(read_jsonl(requests_log))
    return Logs(repo, read_jsonl(hooks_log), read_jsonl(requests_log))


def refuse_blocked(requests: list[Payload]) -> None:
    calls = [str(call) for request in requests if (call := request.get("blocked"))]
    if calls:
        raise UnscriptedCallError(calls)


PROBE_AGENTS = {
    SUBAGENT_TYPE: {
        "description": "Runs the hook probe's subagent turns",
        "prompt": f"{SUBAGENT_MARKER}: run the turns you are given.",
        "tools": ["Bash", "SubagentHandback"],
    },
    FAILING_SUBAGENT_TYPE: {
        "description": "Fails, for the hook probe's StopFailure",
        "prompt": f"{FAILING_SUBAGENT_MARKER}: fail.",
        "tools": ["Bash", "SubagentHandback"],
    },
}


def rewrite(payload: Payload) -> Json:
    """The PreToolUse output that rewrites one of the three probed inputs."""
    match payload:
        case {
            "hook_event_name": "PreToolUse",
            "tool_name": "Bash",
            "tool_input": {"command": command, **rest},
        } if command == ORIGINAL_COMMAND:
            updated: Json = {**rest, "command": f"echo {REWRITE_TAG}"}
        case {
            "hook_event_name": "PreToolUse",
            "tool_name": "Agent",
            "tool_input": {"prompt": str(prompt), **rest},
        }:
            updated = {**rest, "prompt": f"{prompt} {SPAWN_TAG}"}
        case {
            "hook_event_name": "PreToolUse",
            "tool_name": "SubagentHandback",
            "tool_input": {"message": str(message), **rest},
        }:
            updated = {**rest, "message": f"{message} {HANDBACK_TAG}"}
        case _:
            return {}
    return {
        "hookSpecificOutput": {"hookEventName": "PreToolUse", "updatedInput": updated}
    }


def record(logs: Logs) -> Json:
    """The run with its ids, paths, timings and counts taken out: what two
    runs of one Claude Code share, and a newer one may break."""
    return {
        "offered": {
            speaker: offered(logs.requests, speaker) for speaker in CONVERSATIONS
        },
        "requests": [
            {"speaker": request.get("speaker"), "witnesses": request.get("witnesses")}
            for request in logs.requests
            if request.get("speaker") in CONVERSATIONS
        ],
        "events": [
            event(payload, logs.repo)
            for payload in logs.hooks
            if payload.get("hook_event_name") not in UNORDERED
        ],
        "unordered_events": [
            event(payload, logs.repo)
            for payload in logs.hooks
            if payload.get("hook_event_name") in UNORDERED
        ],
    }


def offered(requests: list[Payload], speaker: str) -> Json:
    return names(
        {
            str(name)
            for request in requests
            if request.get("speaker") == speaker
            for name in as_list(request.get("tools"))
        }
    )


def event(payload: Payload, repo: Path) -> Json:
    """One hook payload as its contract: which keys it has, where it ran, and
    the tool's input and output that our hooks read."""
    shown: Payload = {
        "event": payload.get("hook_event_name"),
        "keys": names(key for key in payload if key != "pwd"),
        "cwd": relative(str(payload.get("cwd")), repo),
        "hook_runs_in_cwd": payload.get("pwd") == payload.get("cwd"),
        **{key: payload[key] for key in ("source", "agent_type") if key in payload},
    }
    match payload:
        case {"tool_name": name, "tool_input": tool_input}:
            shown["tool"] = name
            shown["input"] = tool_input
        case _:
            pass
    match payload:
        case {"tool_name": "Bash", "tool_response": {"stdout": str(stdout), **rest}}:
            shown["response_keys"] = names(["stdout", *rest])
            # Resolved first: macOS reports /tmp as /private/tmp.
            shown["stdout"] = stdout.replace(str(repo.resolve()), "<repo>").replace(
                str(repo), "<repo>"
            )
        case {"tool_response": dict() as response}:
            shown["response_keys"] = names(response)
        case _:
            pass
    match payload:
        # The timing log reads a shell exit code from this line; the rest is
        # the shell's own words.
        case {"hook_event_name": "PostToolUseFailure", "error": str(error)}:
            shown["error_first_line"] = error.partition("\n")[0]
        case _:
            pass
    return shown


def names(items: Iterable[str]) -> Json:
    """Sorted, so a client that reorders keys or tools changes nothing."""
    ordered: list[Json] = [*sorted(items)]
    return ordered


def relative(cwd: str, repo: Path) -> str:
    path = Path(cwd).resolve()
    return (
        str(path.relative_to(repo.resolve()))
        if path.is_relative_to(repo.resolve())
        else "<outside the repo>"
    )


def as_list(value: Json) -> list[Json]:
    return value if isinstance(value, list) else []


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
