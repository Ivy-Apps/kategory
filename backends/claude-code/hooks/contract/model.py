"""A scripted stand-in for the Anthropic Messages API, so `probe.py` drives the
real `claude` client offline and the same way every run.

It answers `POST /v1/messages` with one streamed turn
(https://docs.anthropic.com/en/api/messages-streaming), picked by who asks
(the lead, a probe subagent or the compactor) and how many turns that
conversation already holds. A request it has no turn for gets a 400 naming it,
which `claude` reports and exits on, where a 500 would be retried until timeout.
The failing subagent gets a 400 on every request, so it ends in a StopFailure.
A subagent lead resumes the subagent it spawned, which runs beside it.
"""

import json
import re
import threading
from dataclasses import dataclass
from enum import Enum
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from typing import cast, override

# What `json.loads` can return, spelled out because typeshed says Any.
type Json = None | bool | int | float | str | list[Json] | dict[str, Json]
# A JSON object: a hook's payload, a log line, a recorded run.
type Payload = dict[str, Json]

# The probe puts it in its subagent's prompt, which Claude Code sends as that
# subagent's system prompt: the one way to tell its requests from the lead's.
SUBAGENT_MARKER = "HOOK-PROBE-SUBAGENT"
SUBAGENT_TYPE = "probe"
# A 400 to a subagent fires a StopFailure once Claude Code's retries end; one
# to the lead fires none (2.1.348), so a second subagent takes it.
FAILING_SUBAGENT_MARKER = "HOOK-PROBE-FAILING"
FAILING_SUBAGENT_TYPE = "probe-failing"
# A subagent lead resumes the subagent it spawned with SendMessage, as a
# review-lead resumes its reviewer. Neither marker holds SUBAGENT_MARKER.
SUBLEAD_MARKER = "HOOK-PROBE-SUBLEAD"
SUBLEAD_TYPE = "probe-sublead"
RESUMED_MARKER = "HOOK-PROBE-RESUMED"
RESUMED_TYPE = "probe-resumed"
# The SendMessage `to` the script holds until the reply names the agent id
# the spawn's result gave.
RESUMED_AGENT = "<the resumed agent's id>"
AGENT_ID = re.compile(r"agentId:\s*([A-Za-z0-9_-]+)")
# The subagent lead waits for the resumed agent's second hand-back, as
# `state await` does: a bounded poll of the hook log, whose lines are
# `json.dumps` of the payload (client.hook). The resumed agent calls no
# other tool, so its PostToolUse lines are its hand-backs.
AWAIT_COMMAND = (
    "for i in $(seq 1 100); do"
    """ [ "$(grep '"hook_event_name": "PostToolUse"' "$PROBE_HOOK_LOG" """
    f"""| grep -c '"agent_type": "{RESUMED_TYPE}"')" -ge 2 ] && break;"""
    " sleep 0.5; done; echo AWAITED"
)

# The probe's hook rewrites three inputs, each leaving its tag where the
# next request shows the client honoured the rewrite.
ORIGINAL_COMMAND = "echo ORIGINAL"
REWRITE_TAG = "REWRITTEN"
SPAWN_TAG = "SPAWN-TAG"
HANDBACK_TAG = "HANDBACK-TAG"
WITNESSES = (REWRITE_TAG, SPAWN_TAG, HANDBACK_TAG)
HANDBACK_MESSAGE = "PROBE-HANDBACK"
# A call the probe's settings allow that fails: the client sends a
# PostToolUseFailure for it, its error's first line the exit code.
FAILING_COMMAND = "cd missing"
# A scripted call no rule allows, which the mock's classifier blocks: the
# client sends a PermissionDenied for it.
BLOCKED_COMMAND = "make probe-blocked"
# Every request id the mock sends starts with it.
REQUEST_ID_PREFIX = "req_011CProbe"


class Speaker(Enum):
    LEAD = "lead"
    SUBAGENT = "subagent"
    FAILING_SUBAGENT = "failing subagent"
    SUBLEAD = "subagent lead"
    RESUMED = "resumed subagent"
    COMPACT = "compact"
    # Auto mode's safety classifier, asked before a call no rule allows.
    CLASSIFIER = "classifier"


@dataclass(frozen=True, slots=True)
class Text:
    text: str


@dataclass(frozen=True, slots=True)
class ToolUse:
    name: str
    input: dict[str, Json]


type Turn = Text | ToolUse


@dataclass(frozen=True, slots=True)
class Unscripted:
    """A request past its speaker's script: a newer client asks for more."""

    speaker: Speaker
    step: int


@dataclass(frozen=True, slots=True)
class Rejected:
    """A request the mock fails on purpose."""

    reason: str


def bash(command: str) -> ToolUse:
    return ToolUse("Bash", {"command": command, "description": command})


# The conversations, one turn per request. Each Bash call but BLOCKED_COMMAND is
# one the probe's settings allow, and the lead spawns in the foreground, so the
# run needs no permission prompt and ends when the lead does.
SCRIPTS: dict[Speaker, tuple[Turn, ...]] = {
    Speaker.LEAD: (
        bash(ORIGINAL_COMMAND),
        bash("cd sub"),
        bash("pwd"),
        bash(FAILING_COMMAND),
        bash(BLOCKED_COMMAND),
        ToolUse(
            "Agent",
            {
                "subagent_type": SUBAGENT_TYPE,
                "description": "Probe the subagent's hooks",
                "prompt": "Run the probe.",
                "run_in_background": False,
            },
        ),
        ToolUse(
            "Agent",
            {
                "subagent_type": FAILING_SUBAGENT_TYPE,
                "description": "Probe a subagent's failure",
                "prompt": "Fail on purpose.",
                "run_in_background": False,
            },
        ),
        ToolUse(
            "Agent",
            {
                "subagent_type": SUBLEAD_TYPE,
                "description": "Probe a subagent's resume",
                "prompt": "Resume your subagent.",
                "run_in_background": False,
            },
        ),
        Text("LEAD-DONE"),
    ),
    Speaker.SUBAGENT: (
        bash("pwd"),
        bash("cd .."),
        bash("pwd"),
        bash(BLOCKED_COMMAND),
        ToolUse("SubagentHandback", {"message": HANDBACK_MESSAGE}),
    ),
    # It waits for the resume inside its turn: one that ends its turn
    # orphans the resumed agent, whose report then reaches the lead.
    Speaker.SUBLEAD: (
        ToolUse(
            "Agent",
            {
                "subagent_type": RESUMED_TYPE,
                "description": "Probe the resumed subagent",
                "prompt": "Hand back, then resume.",
                "run_in_background": False,
            },
        ),
        ToolUse("SendMessage", {"to": RESUMED_AGENT, "message": "Resume the probe."}),
        bash(AWAIT_COMMAND),
        ToolUse("SubagentHandback", {"message": "PROBE-SUBLEAD-HANDBACK"}),
    ),
    # Resumed, it first ends in text: Claude nudges it to hand back.
    Speaker.RESUMED: (
        ToolUse("SubagentHandback", {"message": "PROBE-FIRST-HANDBACK"}),
        Text("PROBE-NO-HANDBACK"),
        ToolUse("SubagentHandback", {"message": "PROBE-SECOND-HANDBACK"}),
    ),
}

# Auto mode's classifier reads a severity below 50 as allow.
ALLOW = Text("<severity>0</severity>")
BLOCK = Text("<severity>100</severity>")
SUMMARY = Text("<summary>The probe ran.</summary>")


@dataclass(frozen=True, slots=True)
class Seen:
    """What the probe compares from one request: the tools offered, and the
    tags in what is new since the speaker's last turn (tool results, notes)."""

    speaker: Speaker
    tools: list[str]
    witnesses: list[str]
    # The call the classifier was asked about and blocked, when no script issued it.
    blocked: str | None

    def as_json(self) -> Json:
        return {
            "speaker": self.speaker.value,
            "tools": list(self.tools),
            "witnesses": list(self.witnesses),
            "blocked": self.blocked,
        }


def reply(request: dict[str, Json]) -> Turn | Unscripted | Rejected:
    match speaker(request):
        case Speaker.CLASSIFIER:
            scripted_block = BLOCKED_COMMAND in judged_call(request)
            unscripted = unscripted_call(request) is not None
            return BLOCK if scripted_block or unscripted else ALLOW
        case Speaker.COMPACT:
            return SUMMARY
        case Speaker.FAILING_SUBAGENT:
            return Rejected("the probe's failing subagent fails every request")
        case (
            Speaker.LEAD | Speaker.SUBAGENT | Speaker.SUBLEAD | Speaker.RESUMED
        ) as who:
            step = sum(
                1 for message in messages(request) if message.get("role") == "assistant"
            )
            script = SCRIPTS[who]
            return (
                addressed(script[step], request)
                if step < len(script)
                else Unscripted(who, step)
            )


def addressed(turn: Turn, request: dict[str, Json]) -> Turn:
    """The turn with RESUMED_AGENT replaced by the id the spawn's result
    names (`agentId: <id>`, 2.1.348), the one input no script can know."""
    match turn, AGENT_ID.search(text_of(request.get("messages"))):
        case ToolUse(name, {"to": to, **rest}), found if to == RESUMED_AGENT:
            return ToolUse(name, {"to": found[1] if found else to, **rest})
        case _:
            return turn


def seen(request: dict[str, Json]) -> Seen:
    tools = request.get("tools")
    names = (
        [str(tool.get("name")) for tool in tools if isinstance(tool, dict)]
        if isinstance(tools, list)
        else []
    )
    history = messages(request)
    turns = [
        index
        for index, message in enumerate(history)
        if message.get("role") == "assistant"
    ]
    new = text_of(
        [message.get("content") for message in history[turns[-1] + 1 if turns else 0 :]]
    )
    who = speaker(request)
    return Seen(
        who,
        names,
        [tag for tag in WITNESSES if tag in new],
        unscripted_call(request) if who is Speaker.CLASSIFIER else None,
    )


def unscripted_call(request: dict[str, Json]) -> str | None:
    """The call a classifier request judges, unless a script issued it.

    Claude Code 2.1.314 sends the transcript one JSON line per entry, the
    judged call last, as `{"<tool>": "<summary>"}`. The summary is the input
    as the client shows it: a Bash command as is, an Agent prompt or a
    hand-back message after a prefix, with the tag the probe's hook appended.
    So a call is scripted when a scripted call of its tool has an input value
    that ends its untagged summary."""
    call = judged_call(request)
    match cast("Json", json.loads(call)) if call.startswith("{") else None:
        case {**entry} if len(entry) == 1:
            [(name, summary)] = entry.items()
            return None if scripted(name, untagged(str(summary))) else call
        case _:
            return call or "<no call in the classifier's transcript>"


def judged_call(request: dict[str, Json]) -> str:
    """The transcript's last entry, a JSON line, or "" when it holds none."""
    transcript = text_of(request.get("messages")).partition("<transcript>")[2]
    entries = transcript.partition("</transcript>")[0].splitlines()
    return next((entry for entry in reversed(entries) if entry), "")


def scripted(name: str, summary: str) -> bool:
    return any(
        turn.name == name
        and any(
            isinstance(value, str) and summary.endswith(value)
            for value in turn.input.values()
        )
        for script in SCRIPTS.values()
        for turn in script
        if isinstance(turn, ToolUse)
    )


def untagged(summary: str) -> str:
    for tag in WITNESSES:
        summary = summary.removesuffix(f" {tag}")
    return summary


def speaker(request: dict[str, Json]) -> Speaker:
    """Who asks, by what each request kind carries: the classifier asks for
    its verdict tag, the compactor for a `<summary>` block, and only a
    subagent's system prompt holds its marker."""
    match request:
        # Claude Code 2.1.348's local classifier sets no stop sequence: its
        # last user text asks for the verdict in this tag.
        case _ if "<severity>N</severity>" in last_user_text(request):
            return Speaker.CLASSIFIER
        case _ if "<summary>" in last_user_text(request):
            return Speaker.COMPACT
        case _:
            system = text_of(request.get("system"))
            return next(
                (who for marker, who in MARKED_SUBAGENTS if marker in system),
                Speaker.LEAD,
            )


# Each subagent by the marker its system prompt holds, the first match wins.
MARKED_SUBAGENTS = (
    (SUBAGENT_MARKER, Speaker.SUBAGENT),
    (FAILING_SUBAGENT_MARKER, Speaker.FAILING_SUBAGENT),
    (SUBLEAD_MARKER, Speaker.SUBLEAD),
    (RESUMED_MARKER, Speaker.RESUMED),
)


def last_user_text(request: dict[str, Json]) -> str:
    # Claude Code also sends `system` role messages, such as a hand-back notice.
    users = [message for message in messages(request) if message.get("role") == "user"]
    return text_of(users[-1].get("content")) if users else ""


def messages(request: dict[str, Json]) -> list[dict[str, Json]]:
    match request.get("messages"):
        case list() as found:
            return [message for message in found if isinstance(message, dict)]
        case _:
            return []


def text_of(content: Json) -> str:
    """Every string in a content tree, joined: text blocks, tool results, system."""
    match content:
        case str():
            return content
        case list():
            return "\n".join(text_of(item) for item in content)
        case dict():
            return "\n".join(
                text_of(value)
                for key, value in content.items()
                if key in {"text", "content", "input"} or isinstance(value, list)
            )
        case _:
            return ""


def response(turn: Turn, request: dict[str, Json], turn_id: str) -> tuple[str, bytes]:
    """The turn as the API sends it: an SSE stream when the request streams,
    else one JSON message (auto mode's classifier does not stream)."""
    match turn:
        case Text(text):
            block: dict[str, Json] = {"type": "text", "text": text}
            stop = "end_turn"
        case ToolUse(name, tool_input):
            block = {
                "type": "tool_use",
                "id": f"toolu_{turn_id}",
                "name": name,
                "input": tool_input,
            }
            stop = "tool_use"
    usage: Json = {"input_tokens": 1, "output_tokens": 1}
    message: dict[str, Json] = {
        "id": f"msg_{turn_id}",
        "type": "message",
        "role": "assistant",
        "model": request.get("model"),
        "content": [block],
        "stop_reason": stop,
        "stop_sequence": None,
        "usage": usage,
    }
    match request.get("stream"):
        case True:
            return "text/event-stream", stream(message, block)
        case _:
            return "application/json", json.dumps(message).encode()


def request_id(turn_id: str) -> str:
    """Shaped as the API's: `req_011C` and 22 more characters."""
    return f"{REQUEST_ID_PREFIX}{turn_id:0>17}"


def stream(message: dict[str, Json], block: dict[str, Json]) -> bytes:
    """https://docs.anthropic.com/en/api/messages-streaming: the block opens
    empty and its one delta carries the whole text or input."""
    match block:
        case {"type": "text", "text": text}:
            opened: Json = {**block, "text": ""}
            delta: Json = {"type": "text_delta", "text": text}
        case _:
            opened = {**block, "input": {}}
            delta = {
                "type": "input_json_delta",
                "partial_json": json.dumps(block.get("input")),
            }
    events: list[tuple[str, Json]] = [
        (
            "message_start",
            {
                "type": "message_start",
                "message": {**message, "content": [], "stop_reason": None},
            },
        ),
        (
            "content_block_start",
            {"type": "content_block_start", "index": 0, "content_block": opened},
        ),
        (
            "content_block_delta",
            {"type": "content_block_delta", "index": 0, "delta": delta},
        ),
        ("content_block_stop", {"type": "content_block_stop", "index": 0}),
        (
            "message_delta",
            {
                "type": "message_delta",
                "delta": {
                    "stop_reason": message.get("stop_reason"),
                    "stop_sequence": None,
                },
                "usage": message.get("usage"),
            },
        ),
        ("message_stop", {"type": "message_stop"}),
    ]
    return b"".join(
        f"event: {name}\ndata: {json.dumps(data)}\n\n".encode() for name, data in events
    )


def serve(log: Path) -> ThreadingHTTPServer:
    """Listens on a free port of 127.0.0.1 in a daemon thread, appending what
    each request offered to `log`. The caller shuts it down."""
    counter = iter(range(1_000_000))
    lock = threading.Lock()

    class Handler(BaseHTTPRequestHandler):
        protocol_version: str = "HTTP/1.1"

        def do_POST(self) -> None:
            body = self.rfile.read(int(self.headers.get("content-length", "0")))
            request = cast("dict[str, Json]", json.loads(body))
            with lock:
                with log.open("a") as out:
                    _ = out.write(json.dumps(seen(request).as_json()) + "\n")
                turn_id = str(next(counter))
            match reply(request) if self.path.startswith("/v1/messages") else None:
                case Text() | ToolUse() as turn:
                    self.send(turn_id, 200, *response(turn, request, turn_id))
                case Unscripted(who, step):
                    self.fail(
                        turn_id,
                        f"the probe's mock has no turn {step} for the {who.value}",
                    )
                case Rejected(reason):
                    self.fail(turn_id, reason)
                case None:
                    self.fail(turn_id, f"the probe's mock does not serve {self.path}")

        def fail(self, turn_id: str, message: str) -> None:
            error = {
                "type": "error",
                "error": {"type": "invalid_request_error", "message": message},
            }
            self.send(turn_id, 400, "application/json", json.dumps(error).encode())

        def send(
            self, turn_id: str, status: int, content_type: str, body: bytes
        ) -> None:
            self.send_response(status)
            # The API names every response, errors too: the client logs it as
            # the transcript's `requestId` and the OTel event's `request_id`.
            self.send_header("request-id", request_id(turn_id))
            self.send_header("content-type", content_type)
            self.send_header("content-length", str(len(body)))
            self.end_headers()
            _ = self.wfile.write(body)

        @override
        def log_message(self, format: str, *args: object) -> None:
            pass

    server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    return server
