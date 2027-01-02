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
ends in a StopFailure. At each SubagentStart the hook records line 0 of the
starting agent's transcript. Claude has written none yet, so a worker binds
by its prompt at its next hook, not its start. The settings' telemetry goes to a `state listener` of
the run's own, and each request the transcripts name must have its one usage
row there, under the same session and agent.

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
import re
import socket
import subprocess
import sys
import tempfile
import time
from collections import Counter
from collections.abc import Generator, Iterable
from contextlib import contextmanager
from dataclasses import dataclass
from pathlib import Path
from typing import cast
from urllib.parse import urlsplit, urlunsplit

import live
from client import (
    AUTO_MODE_RUN,
    PINNED_CLOCK,
    ClaudeFailedError,
    claude,
    claude_version,
    hook,
    offline_env,
    read_jsonl,
)
from model import (
    FAILING_SUBAGENT_MARKER,
    FAILING_SUBAGENT_TYPE,
    HANDBACK_TAG,
    ORIGINAL_COMMAND,
    REQUEST_ID_PREFIX,
    RESUMED_MARKER,
    RESUMED_TYPE,
    REWRITE_TAG,
    SCRIPTS,
    SPAWN_TAG,
    SUBAGENT_MARKER,
    SUBAGENT_TYPE,
    SUBLEAD_MARKER,
    SUBLEAD_TYPE,
    Json,
    Payload,
    Speaker,
    ToolUse,
    reply,
    seen,
    serve,
)

# The speakers whose tools and witnesses are the contract; the classifier's
# and compactor's requests are the client's business.
CONVERSATIONS = ("lead", "subagent")
# The resume scenario's agent types, each with its speaker in model.py.
RESUMING = {SUBLEAD_TYPE: Speaker.SUBLEAD.value, RESUMED_TYPE: Speaker.RESUMED.value}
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
# The settings key telemetry.nix points at `state listener`.
ENDPOINT = "OTEL_EXPORTER_OTLP_LOGS_ENDPOINT"
LISTENER_START_SECONDS = 10
# Claude Code's model on the transcript lines it writes itself, such as an API
# error's: no request it made.
SYNTHETIC_MODEL = "<synthetic>"
USAGE_QUERY = "SELECT request_id, session_id, agent_id FROM usage WHERE source = 'otel'"


@dataclass(frozen=True, slots=True)
class RequestIds:
    """One model request as a transcript or a usage row names it. The agent is
    None for the lead's."""

    request_id: str
    session_id: str
    agent_id: str | None


@dataclass(frozen=True, slots=True)
class Logs:
    """What one probe run left: the repo it ran in, every hook payload, what
    the mock saw of every request, each request the transcripts name, and the
    listener's usage rows."""

    repo: Path
    hooks: list[Payload]
    requests: list[Payload]
    transcript: list[RequestIds]
    otel: list[RequestIds]


class ListenerFailedError(Exception):
    def __init__(self, stderr: str) -> None:
        super().__init__(f"`state listener` did not start:\n{stderr}")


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
            return hook(
                Path(os.environ[HOOK_LOG]), with_line_0(sys.stdin.read()), rewrite
            )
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
        except (ClaudeFailedError, UnscriptedCallError, ListenerFailedError) as error:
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
    store, exporting = work / "state", work / "settings.json"
    commands = repo / ".claude" / "commands"
    for directory in (repo / "sub", commands, config, home):
        directory.mkdir(parents=True)
    _ = (commands / f"{COMMAND}.md").write_text("Run the probe.\n")
    hooks_log, requests_log = work / "hooks.jsonl", work / "requests.jsonl"
    with listening(store) as port:
        shipped = cast("Payload", json.loads(settings.read_text()))
        _ = exporting.write_text(json.dumps(exporting_to(port, shipped)))
        server = serve(requests_log, reply)
        try:
            env = {
                **offline_env(server.server_port, home),
                "CLAUDE_CONFIG_DIR": str(config),
                HOOK_LOG: str(hooks_log),
            }
            base = [*PINNED_CLOCK, "claude", *AUTO_MODE_RUN]
            base += ["--setting-sources", "project", "--settings", str(exporting)]
            session = claude(
                [
                    *base,
                    "--agents",
                    json.dumps(PROBE_AGENTS),
                    "--allowedTools",
                    "Bash(echo *)",
                    "Bash(cd *)",
                    "Bash(pwd)",
                    # Its classifier summary ends in a recap no script holds.
                    "SendMessage",
                    "--",
                    f"/{COMMAND}",
                ],
                repo,
                env,
                TIMEOUT_SECONDS,
            )
            _ = claude(
                [*base, "--resume", session, "/compact"], repo, env, TIMEOUT_SECONDS
            )
        finally:
            server.shutdown()
            # Even when `claude` failed: a blocked call likely made it fail, and
            # naming the call is the clearer report.
            refuse_blocked(requests_seen(requests_log))
    # The listener answers only once the rows are stored, and Claude Code
    # flushes its telemetry before it exits.
    return Logs(
        repo,
        read_jsonl(hooks_log),
        requests_seen(requests_log),
        transcript_requests(config),
        usage_rows(store),
    )


def requests_seen(log: Path) -> list[Payload]:
    """What the record compares of each request the mock logged."""
    return [seen(request).as_json() for request in read_jsonl(log)]


def refuse_blocked(requests: list[Payload]) -> None:
    calls = [str(call) for request in requests if (call := request.get("blocked"))]
    if calls:
        raise UnscriptedCallError(calls)


@contextmanager
def listening(store: Path) -> Generator[int]:
    """Runs `state listener` on a free port of 127.0.0.1, its store under
    `store`, until the block ends, and yields the port."""
    port = free_port()
    with subprocess.Popen(
        ["state", "listener", "--port", str(port)],
        env=state_env(store),
        stdin=subprocess.DEVNULL,
        stderr=subprocess.PIPE,
        text=True,
    ) as listener:
        try:
            wait_until_open(port, listener)
            yield port
        finally:
            listener.terminate()


def free_port() -> int:
    """A port the kernel picks as free. Another process may take it before
    the listener binds: the listener then exits naming it, and the run fails."""
    with socket.socket() as probe:
        probe.bind(("127.0.0.1", 0))
        return int(cast("tuple[str, int]", probe.getsockname())[1])


def wait_until_open(port: int, listener: subprocess.Popen[str]) -> None:
    deadline = time.monotonic() + LISTENER_START_SECONDS
    while listener.poll() is None and time.monotonic() < deadline:
        try:
            socket.create_connection(("127.0.0.1", port), timeout=1).close()
        except ConnectionRefusedError:
            time.sleep(0.05)
        else:
            return
    listener.kill()
    raise ListenerFailedError(listener.communicate()[1])


def exporting_to(port: int, settings: Payload) -> Payload:
    """The settings with their telemetry endpoint on `port`, its path kept."""
    match settings:
        case {"env": {"OTEL_EXPORTER_OTLP_LOGS_ENDPOINT": str(endpoint), **env}}:
            moved = urlunsplit(urlsplit(endpoint)._replace(netloc=f"127.0.0.1:{port}"))
            return {**settings, "env": {**env, ENDPOINT: moved}}
        case _:
            raise ValueError(f"the probe's settings name no {ENDPOINT}")


def transcript_requests(config: Path) -> list[RequestIds]:
    """Each request the session's and its subagents' transcripts name, once:
    a request's content blocks are lines of their own."""
    found = (
        transcript_request(line)
        for path in sorted(config.glob("projects/**/*.jsonl"))
        for line in read_jsonl(path)
    )
    return list(dict.fromkeys(request for request in found if request))


def transcript_request(line: Payload) -> RequestIds | None:
    match line:
        case {
            "requestId": str(request),
            "sessionId": str(session),
            "message": {"model": str(model)},
        } if model != SYNTHETIC_MODEL:
            agent = line.get("agentId")
            return RequestIds(
                request, session, agent if isinstance(agent, str) else None
            )
        case _:
            return None


def usage_rows(store: Path) -> list[RequestIds]:
    """The listener's rows, read back with `state sql` as TSV under a header
    line, NULL as `\\N`."""
    result = subprocess.run(
        ["state", "sql", USAGE_QUERY],
        env=state_env(store),
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        check=True,
    )
    rows = (line.split("\t") for line in result.stdout.splitlines()[1:])
    return [
        RequestIds(request, session, None if agent == "\\N" else agent)
        for request, session, agent in rows
    ]


def state_env(store: Path) -> dict[str, str]:
    """The env of a `state` call on the run store under `store`."""
    return {"PATH": os.environ["PATH"], "XDG_STATE_HOME": str(store)}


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
    # It may send only as its tool list names SendMessage (2.1.348).
    SUBLEAD_TYPE: {
        "description": "Resumes its subagent, for the hook probe",
        "prompt": f"{SUBLEAD_MARKER}: run the turns you are given.",
        "tools": ["Agent", "Bash", "SendMessage", "SubagentHandback"],
    },
    RESUMED_TYPE: {
        "description": "Is resumed, for the hook probe",
        "prompt": f"{RESUMED_MARKER}: run the turns you are given.",
        # Claude Code refuses an agent whose only tool is SubagentHandback
        # (2.1.348); it calls no Bash, so its PostToolUse lines are its
        # hand-backs.
        "tools": ["Bash", "SubagentHandback"],
    },
}


# The key the recording hook adds to a SubagentStart's payload: no Claude key.
LINE_0 = "probe_line_0"


def with_line_0(stdin: str) -> str:
    """A SubagentStart's payload with line 0 of the starting agent's own
    transcript as the hook found it, the agent's prompt (claude_adapter's
    `calling`); any other payload as it came."""
    payload = cast("Payload", json.loads(stdin))
    match payload:
        case {
            "hook_event_name": "SubagentStart",
            "transcript_path": str(main),
            "agent_id": str(agent),
        }:
            own = Path(main).with_suffix("") / "subagents" / f"agent-{agent}.jsonl"
            return json.dumps(payload | {LINE_0: first_line(own)})
        case _:
            return stdin


def first_line(path: Path) -> Json:
    """Line 0's type and content, or None when there is no whole line 0."""
    try:
        with path.open() as file:
            line = file.readline()
        parsed = cast("Json", json.loads(line))
    except (OSError, ValueError):
        return None
    match parsed:
        case {"type": kind, "message": {"content": content}}:
            return {"type": kind, "content": content}
        case _:
            return None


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
            and payload.get("agent_type") not in RESUMING
        ],
        "resume": resume(logs),
        "unordered_events": [
            event(payload, logs.repo)
            for payload in logs.hooks
            if payload.get("hook_event_name") in UNORDERED
        ],
        "otel": joined(logs.transcript, logs.otel),
    }


def resume(logs: Logs) -> Json:
    """The subagent lead and the agent it resumes, each on its own: the
    resumed agent runs beside its lead, so their lines interleave by race.
    Per agent type: how many agent ids and which sessions, by order of
    first appearance in the run, its hook events and its requests' tools
    and witnesses. One id and the lead's session pin that a resume
    continues the same agent, which the kernel binds by both."""
    sessions = list(
        dict.fromkeys(str(payload.get("session_id")) for payload in logs.hooks)
    )
    ids = {
        str(payload.get("agent_id"))
        for payload in logs.hooks
        if payload.get("agent_type") in RESUMING
    }
    shown: Payload = {}
    for agent_type, speaker in RESUMING.items():
        payloads = [p for p in logs.hooks if p.get("agent_type") == agent_type]
        shown[agent_type] = {
            "agent_ids": len({str(payload.get("agent_id")) for payload in payloads}),
            "sessions": names(
                {
                    f"session {sessions.index(str(p.get('session_id'))) + 1}"
                    for p in payloads
                }
            ),
            "offered": offered(logs.requests, speaker),
            "witnesses": witnesses(logs.requests, speaker),
            "events": [
                without_ids(event(payload, logs.repo), ids) for payload in payloads
            ],
        }
    return shown


def witnesses(requests: list[Payload], speaker: str) -> list[Json]:
    """What each of the speaker's requests witnessed, in order but for the
    race `settled` takes out."""
    by_request = [
        request.get("witnesses")
        for request in requests
        if request.get("speaker") == speaker
    ]
    return settled(by_request) if speaker == Speaker.SUBLEAD.value else by_request


def settled(by_request: list[Json]) -> list[Json]:
    """The subagent lead's witnesses, those after its SendMessage turn by
    count, fewest first. The resumed agent runs beside its lead, so the notice
    of its second hand-back reaches the lead in the request after SendMessage
    or in the one after its wait: a race, not the contract. The requests up to
    the send keep their order: the first hand-back is in the spawn's result."""
    sent = 1 + next(
        index
        for index, turn in enumerate(SCRIPTS[Speaker.SUBLEAD])
        if isinstance(turn, ToolUse) and turn.name == "SendMessage"
    )
    return by_request[:sent] + sorted(
        by_request[sent:], key=lambda tags: len(as_list(tags))
    )


def without_ids(shown: Json, ids: set[str]) -> Json:
    """`shown` with each agent id named `<agent id>`: SendMessage's input
    and response name the agent it resumes."""
    text = json.dumps(shown)
    for agent in ids:
        text = text.replace(agent, "<agent id>")
    return cast("Json", json.loads(text))


def joined(transcript: list[RequestIds], otel: list[RequestIds]) -> Json:
    """How each transcript request meets the listener's rows, counted by who
    sent it: a healthy one has `one row`, under its session and agent."""
    counts = Counter(
        ("lead" if request.agent_id is None else "subagent", join(request, otel))
        for request in transcript
    )
    shown: dict[str, Json] = {}
    for (who, outcome), count in sorted(counts.items()):
        shown[who] = {**cast("Payload", shown.get(who, {})), outcome: count}
    return shown


def join(request: RequestIds, otel: list[RequestIds]) -> str:
    match [row for row in otel if row.request_id == request.request_id]:
        case [row]:
            return ", ".join(
                [
                    "one row",
                    *(
                        ["another session"]
                        if row.session_id != request.session_id
                        else []
                    ),
                    *(["another agent"] if row.agent_id != request.agent_id else []),
                ]
            )
        case rows:
            return f"{len(rows)} rows"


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
        "keys": names(key for key in payload if key not in ("pwd", LINE_0)),
        "cwd": relative(str(payload.get("cwd")), repo),
        "hook_runs_in_cwd": payload.get("pwd") == payload.get("cwd"),
        **{key: payload[key] for key in ("source", "agent_type") if key in payload},
        # At a SubagentStart: line 0, which the binding reads. Claude has not
        # written it yet, so the start binds nothing and the next hook does.
        **({"line_0": payload[LINE_0]} if LINE_0 in payload else {}),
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
        # the shell's own words. A failed subagent's names the mock's request
        # id, which counts every request the run made.
        case {"hook_event_name": "PostToolUseFailure", "error": str(error)}:
            shown["error_first_line"] = re.sub(
                rf"{REQUEST_ID_PREFIX}\d+", "<request id>", error.partition("\n")[0]
            )
        case {"hook_event_name": "PermissionDenied", "reason": reason}:
            shown["reason"] = reason
        # Not a StopFailure's: its error text may vary per run.
        case {"hook_event_name": "SubagentStop", "last_assistant_message": said}:
            shown["last_assistant_message"] = said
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
