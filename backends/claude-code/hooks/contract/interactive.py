"""The interactive case of `probe-agents-hooks`: what a typed session leaves in
its transcript. Only there does Claude Code mark the person's words
(`origin.kind`): `claude -p` marks none. The adapter reads them for the
`messages` of its events.

It types into the real client in tmux, against model.py's mock. The lead's
shell call runs until a second message is queued, then a subagent makes a call
of its own. Not in auto mode, a typed session's default, so it needs no classifier and no pinned clock.
"""

import json
import os
import subprocess
import time
from collections.abc import Callable, Mapping
from pathlib import Path

from client import HOOK_LOG, offline_env, read_jsonl
from model import (
    SUBAGENT_MARKER,
    SUBAGENT_TYPE,
    Json,
    Payload,
    Speaker,
    Text,
    Turn,
    bash,
    serve,
    spawn,
    speaker,
    turns_taken,
)

TYPED = "Run the typed probe."
QUEUED = "Queued while it ran."
# The lead's first call ends once the probe has queued its second message.
RELEASED = "released"
WAIT_COMMAND = (
    f'for i in $(seq 1 300); do [ -e "$(dirname "${HOOK_LOG}")/{RELEASED}" ]'
    " && break; sleep 0.1; done; echo RELEASED"
)
SCRIPTS: dict[Speaker, tuple[Turn, ...]] = {
    Speaker.LEAD: (
        bash(WAIT_COMMAND),
        spawn(SUBAGENT_TYPE, "Probe a subagent's call", "Run the probe."),
        Text("LEAD-DONE"),
    ),
    Speaker.SUBAGENT: (bash("pwd"), Text("SUBAGENT-DONE")),
}
AGENTS = {
    SUBAGENT_TYPE: {
        "description": "Makes one call, for the hook probe",
        "prompt": f"{SUBAGENT_MARKER}: run the turns you are given.",
        "tools": ["Bash"],
    }
}
# What the client's input box opens with.
PROMPT_SIGN = "\N{HEAVY RIGHT-POINTING ANGLE QUOTATION MARK ORNAMENT}"
STEP_SECONDS = 60
# Claude Code writes a line up to 0.16 s after its time (2.1.357).
FLUSH_SECONDS = 1


class InteractiveFailedError(Exception):
    def __init__(self, waited_for: str, screen: str) -> None:
        super().__init__(f"the typed session never showed {waited_for}:\n{screen}")


def reply(request: Payload) -> Turn:
    """The speaker's next turn. The client's own side requests, such as a
    session title's, offer no tools or come past the script: any text does."""
    script = SCRIPTS.get(speaker(request), ()) if request.get("tools") else ()
    step = turns_taken(request)
    return script[step] if step < len(script) else Text("ok")


def observe(work: Path, settings: Path) -> Json:
    """Runs the typed session under `work` and gives its record."""
    repo, config, home = work / "repo", work / "config", work / "home"
    for directory in (repo, config, home):
        directory.mkdir(parents=True)
    hooks_log = work / "hooks.jsonl"
    server = serve(work / "requests.jsonl", reply)
    env = offline_env(server.server_port, home) | {
        "CLAUDE_CONFIG_DIR": str(config),
        HOOK_LOG: str(hooks_log),
        "LANG": "C.UTF-8",
        "TERM": "xterm-256color",
    }
    _ = (config / ".claude.json").write_text(
        json.dumps(past_first_run(repo, env["ANTHROPIC_API_KEY"]))
    )
    client = ["claude", "--setting-sources", "project", "--settings", str(settings)]
    client += ["--agents", json.dumps(AGENTS), "--allowedTools", "Bash"]
    client += ["--permission-mode", "default"]
    tmux = Tmux(work / "tmux.sock", env)
    try:
        tmux.start(repo, client)
        tmux.wait("its input box", lambda: PROMPT_SIGN in tmux.screen())
        tmux.send(TYPED)
        tmux.wait("its first call", lambda: fired(hooks_log, "PreToolUse"))
        tmux.send(QUEUED)
        tmux.wait("the queued message", lambda: QUEUED in transcripts(config))
        (work / RELEASED).touch()
        tmux.wait("its stop", lambda: fired(hooks_log, "Stop"))
        time.sleep(FLUSH_SECONDS)
    finally:
        tmux.quit()
        server.shutdown()
    return record(read_jsonl(hooks_log))


def past_first_run(repo: Path, key: str) -> Json:
    """The client's own config, as it stands once a person answered its
    first-run, API key and trust dialogs."""
    return {
        "hasCompletedOnboarding": True,
        "customApiKeyResponses": {"approved": [key], "rejected": []},
        "projects": {str(repo.resolve()): {"hasTrustDialogAccepted": True}},
    }


def fired(hooks_log: Path, event: str) -> bool:
    return any(p.get("hook_event_name") == event for p in read_jsonl(hooks_log))


def transcripts(config: Path) -> str:
    return "".join(path.read_text() for path in config.glob("projects/*/*.jsonl"))


def record(hooks: list[Payload]) -> Json:
    """The lines that carry a typed message, and whose call each PreToolUse
    was: a subagent's names the lead's transcript too."""
    lead = Path(str(hooks[0].get("transcript_path")))
    said = [line for line in map(said_line, read_jsonl(lead)) if line]
    calls: list[Json] = [
        {
            "tool": payload.get("tool_name"),
            "names_an_agent": "agent_id" in payload,
            "names_the_leads_transcript": payload.get("transcript_path") == str(lead),
        }
        for payload in hooks
        if payload.get("hook_event_name") == "PreToolUse"
    ]
    return {"said": [*said], "calls": calls}


def said_line(line: Payload) -> Payload | None:
    """A line the adapter reads a message from, its id and time as whether
    they are there. Any other line that holds the words is no such line."""
    match line:
        case {"type": "user", "message": {"content": content}, **rest}:
            message_id, origin = rest.get("uuid"), rest.get("origin")
        case {
            "type": "attachment",
            "attachment": {"type": "queued_command", "prompt": content, **queued},
        }:
            message_id, origin = queued.get("source_uuid"), queued.get("origin")
        case _:
            return None
    if content not in (TYPED, QUEUED):
        return None
    return {
        "type": line["type"],
        "content": content,
        "origin": origin,
        "has_id": isinstance(message_id, str),
        "has_time": isinstance(line.get("timestamp"), str),
    }


class Tmux:
    """One session on a tmux server of its own, which keeps `env`."""

    def __init__(self, socket: Path, env: Mapping[str, str]) -> None:
        self.socket: Path = socket
        self.env: Mapping[str, str] = env

    def start(self, cwd: Path, argv: list[str]) -> None:
        size = ("-x", "180", "-y", "50")
        _ = self.run("new-session", "-d", *size, "-c", str(cwd), *argv)

    def send(self, text: str) -> None:
        """Types `text`, and Enter once the client shows it: an Enter that
        comes along with the text reads as a pasted newline."""
        _ = self.run("send-keys", "-l", text)
        self.wait(f"the typed {text!r}", lambda: text in self.screen())
        _ = self.run("send-keys", "Enter")

    def screen(self) -> str:
        return self.run("capture-pane", "-p")

    def wait(self, what: str, there: Callable[[], bool]) -> None:
        deadline = time.monotonic() + STEP_SECONDS
        while not there():
            if time.monotonic() > deadline:
                raise InteractiveFailedError(what, self.screen())
            time.sleep(0.1)

    def quit(self) -> None:
        """Ends the client and waits for it: it still writes as it ends. One
        that ended by itself took the server with it."""
        client = self.end("display-message", "-p", "#{pane_pid}")
        _ = self.end("kill-server")
        deadline = time.monotonic() + STEP_SECONDS
        while client and runs(int(client)) and time.monotonic() < deadline:
            time.sleep(0.1)

    def end(self, *args: str) -> str:
        """A command's output, "" when the server is gone."""
        return subprocess.run(
            self.argv(*args), env=self.env, capture_output=True, text=True, check=False
        ).stdout.strip()

    def run(self, *args: str) -> str:
        return subprocess.run(
            self.argv(*args), env=self.env, capture_output=True, text=True, check=True
        ).stdout

    def argv(self, *args: str) -> list[str]:
        return ["tmux", "-u", "-f", "/dev/null", "-S", str(self.socket), *args]


def runs(pid: int) -> bool:
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    return True
