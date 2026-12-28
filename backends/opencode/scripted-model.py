"""A scripted stand-in for an OpenAI-compatible chat completions API, so
check-headless.sh and check-headless-review.sh run opencode-kategory-review
offline and the same way every run.

It answers `POST .../chat/completions` with one streamed turn
(https://platform.openai.com/docs/api-reference/chat-streaming), picked by
the request. A title request gets a title. Any other is an agent's: the first
agent of the script whose `model` is the request's and whose `match` is in
the request's first user message, its brief. Its turn is the one at the
count of tool results the request holds, so its first turn answers its brief
and each later one the call before. The script, a JSON file:

    {"agents": [{"model": <id>, "match": <text>, "turns": [<turn>, ...]}, ...]}

A turn is one of:

    {"text": <text>}                 a final text: the agent's hand-back
    {"tool": <name>, "args": {...}}  one tool call
    {"hang": true}                   no answer ever: a hung agent
    {"fail": <why>}                  a 400 naming why

A text or tool turn may add "prompt_tokens": <n>, its usage's prompt tokens.
A streamed turn ends with a usage chunk (`usage_chunk`).

A 400 is what OpenCode reports and gives up on, where a 500 would be
retried. A request with no agent or no turn gets one too, naming it.

An agent may name a capture, what it received as one file:

    "capture": {"flavor": <name>, "name": <name>, "sent": [{"owner": "kernel" | "brief", "text": <text>}, ...]}

Each of its requests rewrites <captures-dir>/<name>.json before the reply, so
the last one, which holds all before it, stays: the capture's own keys and

    {"system": [<text>, ...], "messages": [{"role", "text"}, ...], "tools": [{"name", "description", "schema"}, ...]}

`messages` holds one entry per content part of every message but the system
ones, in order, tool results included. An assistant's tool calls are this
script's own words, so they are no entry. A part that is not text gets a 400
and writes nothing: a capture never drops a part unsaid.

It appends each request but a title one to <requests-file>, one JSON object
per line with its `model`, its `system` prompt, its `brief`, its `tools` and
its tool `results`, so a check sees which models and agents ran and what each
was told.

Usage: scripted-model.py <port-file> <requests-file> <script-file>
<captures-dir>. A script's model is a bare model id. It listens on a free loopback port and writes the
port to <port-file> once it accepts connections.
"""

import json
import sys
import threading
from dataclasses import dataclass
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from typing import cast, override

# What `json.loads` can return, spelled out because typeshed says Any.
type Json = None | bool | int | float | str | list[Json] | dict[str, Json]
type Payload = dict[str, Json]


@dataclass(frozen=True, slots=True)
class Text:
    text: str
    prompt_tokens: int


@dataclass(frozen=True, slots=True)
class ToolCall:
    name: str
    arguments: Payload
    prompt_tokens: int


@dataclass(frozen=True, slots=True)
class Hang:
    pass


@dataclass(frozen=True, slots=True)
class Fail:
    why: str


type Turn = Text | ToolCall | Hang | Fail


@dataclass(frozen=True, slots=True)
class Capture:
    """The file an agent's requests go to, and the keys it copies from the
    script as they are: probe-hooks.py writes them."""

    name: str
    given: Payload


@dataclass(frozen=True, slots=True)
class Agent:
    model: str
    match: str
    turns: tuple[Turn, ...]
    capture: Capture | None


type Script = tuple[Agent, ...]


def answer(script: Script, captures: Path, request: Payload) -> Turn:
    """The reply to one agent's request, its capture written first."""
    model = request.get("model")
    brief = first_user_text(request)
    agent = next((a for a in script if a.model == model and a.match in brief), None)
    match agent:
        case Agent(capture=Capture(name, given)):
            match received(request):
                case Fail() as refused:
                    return refused
                case dict() as parts:
                    file = captures / f"{name}.json"
                    file.parent.mkdir(parents=True, exist_ok=True)
                    _ = file.write_text(json.dumps(given | parts))
        case _:
            pass
    return turn(agent, request)


def turn(agent: Agent | None, request: Payload) -> Turn:
    count = len(results(request))
    match agent:
        case Agent(turns=turns) if count < len(turns):
            return turns[count]
        case _:
            return Fail(
                f"no turn for model={request.get('model')} tool_results={count}"
            )


def received(request: Payload) -> Payload | Fail:
    """All the request gives its agent, as a capture holds it."""
    system_texts: list[Json] = []
    others: list[Json] = []
    for message in messages(request):
        role = message.get("role")
        for part in content_parts(message):
            match part:
                case (str() as text) | {"type": "text", "text": str() as text}:
                    if role == "system":
                        system_texts.append(text)
                    else:
                        others.append({"role": role, "text": text})
                case _:
                    return Fail(
                        f"a {role} message holds a part that is not text: {json.dumps(part)}"
                    )
    return {"system": system_texts, "messages": others, "tools": [*tools(request)]}


def content_parts(message: Payload) -> list[Json]:
    """The message's content: none, one string or a list of parts."""
    match message.get("content"):
        case None:
            return []
        case list() as parts:
            return parts
        case whole:
            return [whole]


def is_title(request: Payload) -> bool:
    """OpenCode asks for a session title with no tools and a system prompt
    about titles; an agent sends its tools."""
    return not request.get("tools") and "title" in system(request).lower()


def system(request: Payload) -> str:
    """The request's system prompt, its system messages joined."""
    return " ".join(
        str(m.get("content")) for m in messages(request) if m.get("role") == "system"
    )


def first_user_text(request: Payload) -> str:
    """The text of the request's first user message: a string, or a list of
    parts whose text ones are joined."""
    users = (m.get("content") for m in messages(request) if m.get("role") == "user")
    match next(users, None):
        case str() as text:
            return text
        case list() as parts:
            return " ".join(
                str(part.get("text"))
                for part in parts
                if isinstance(part, dict) and part.get("type") == "text"
            )
        case _:
            return ""


def tools(request: Payload) -> list[Payload]:
    """The request's tools, each its function's name, description and schema."""
    match request.get("tools"):
        case list() as listed:
            return [
                {
                    "name": f.get("name"),
                    "description": f.get("description"),
                    "schema": f.get("parameters"),
                }
                for t in listed
                if isinstance(t, dict) and isinstance(f := t.get("function"), dict)
            ]
        case _:
            return []


def results(request: Payload) -> list[str]:
    """The text of each tool result the request holds, oldest first."""
    return [str(m.get("content")) for m in messages(request) if m.get("role") == "tool"]


def messages(request: Payload) -> list[Payload]:
    match request.get("messages"):
        case list() as listed:
            return [m for m in listed if isinstance(m, dict)]
        case _:
            return []


def parse_script(raw: Json) -> Script:
    """The script file's agents; a malformed one fails at start."""
    match raw:
        case {"agents": list() as agents}:
            return tuple(parse_agent(agent) for agent in agents)
        case _:
            raise ValueError(f"not a script: {raw}")


def parse_agent(raw: Json) -> Agent:
    match raw:
        case {
            "model": str() as model,
            "match": str() as match,
            "turns": list() as turns,
            **rest,
        }:
            return Agent(
                model,
                match,
                tuple(parse_turn(t) for t in turns),
                parse_capture(rest.get("capture")),
            )
        case _:
            raise ValueError(f"not an agent: {raw}")


def parse_capture(raw: Json) -> Capture | None:
    match raw:
        case None:
            return None
        case {"name": str() as name}:
            return Capture(name, raw)
        case _:
            raise ValueError(f"not a capture: {raw}")


def parse_turn(raw: Json) -> Turn:
    match raw:
        case {"text": str() as text, **rest}:
            return Text(text, prompt_tokens(rest))
        case {"tool": str() as name, "args": dict() as arguments, **rest}:
            return ToolCall(name, arguments, prompt_tokens(rest))
        case {"hang": True}:
            return Hang()
        case {"fail": str() as why}:
            return Fail(why)
        case _:
            raise ValueError(f"not a turn: {raw}")


def prompt_tokens(rest: dict[str, Json]) -> int:
    # A mapping pattern matches any superset: `others` catches the rest.
    match rest:
        case {"prompt_tokens": int() as tokens, **others} if not others:
            return tokens
        case {**others} if not others:
            return PROMPT_TOKENS
        case _:
            raise ValueError(f"not a turn's extra: {rest}")


def stream(reply: Text | ToolCall) -> bytes:
    """The turn as server-sent events, ending with OpenAI's [DONE]."""
    delta: Payload
    match reply:
        case Text(text, _):
            delta = {"role": "assistant", "content": text}
            finish = "stop"
        case ToolCall(name, arguments, _):
            call: Payload = {
                "index": 0,
                "id": f"call_{name}",
                "type": "function",
                "function": {"name": name, "arguments": json.dumps(arguments)},
            }
            delta = {"role": "assistant", "content": None, "tool_calls": [call]}
            finish = "tool_calls"
    events = [
        chunk(delta, None),
        chunk({}, finish),
        usage_chunk(reply.prompt_tokens),
        "[DONE]",
    ]
    return "".join(f"data: {event}\n\n" for event in events).encode()


# Each kind of token a distinct non-zero count, so a check sees a swapped or
# dropped kind: 700 fresh input, 300 cached, 50 output, 20 reasoning.
# OpenAI counts cached tokens inside prompt_tokens and reasoning tokens inside
# completion_tokens. A turn's `prompt_tokens` replaces the 1000.
PROMPT_TOKENS = 1000


def usage_chunk(prompt: int) -> str:
    """The stream's last chunk before [DONE], as OpenAI sends it with
    `stream_options.include_usage`: no choices, the turn's usage."""
    usage: Payload = {
        "prompt_tokens": prompt,
        "completion_tokens": 70,
        "total_tokens": prompt + 70,
        "prompt_tokens_details": {"cached_tokens": 300},
        "completion_tokens_details": {"reasoning_tokens": 20},
    }
    return json.dumps(
        {
            "id": "scripted",
            "object": "chat.completion.chunk",
            "created": 0,
            "model": "scripted",
            "choices": [],
            "usage": usage,
        }
    )


def chunk(delta: Payload, finish: str | None) -> str:
    return json.dumps(
        {
            "id": "scripted",
            "object": "chat.completion.chunk",
            "created": 0,
            "model": "scripted",
            "choices": [{"index": 0, "delta": delta, "finish_reason": finish}],
        }
    )


def handler(
    script: Script, requests_file: Path, captures: Path
) -> type[BaseHTTPRequestHandler]:
    class Handler(BaseHTTPRequestHandler):
        def do_POST(self) -> None:
            request = cast(
                "Payload",
                json.loads(self.rfile.read(int(self.headers["Content-Length"]))),
            )
            reply: Turn
            if is_title(request):
                reply = Text("Headless check", PROMPT_TOKENS)
            else:
                logged = {
                    "model": request.get("model"),
                    "system": system(request),
                    "brief": first_user_text(request),
                    "tools": tools(request),
                    "results": results(request),
                }
                with requests_file.open("a") as requests:
                    _ = requests.write(json.dumps(logged) + "\n")
                reply = answer(script, captures, request)
            match reply:
                case Hang():
                    # Held until the server dies: its threads are daemons.
                    _ = threading.Event().wait()
                case Fail(why):
                    error = {"error": {"message": why, "type": "invalid_request_error"}}
                    self.send(400, "application/json", json.dumps(error).encode())
                case Text() | ToolCall():
                    self.send(200, "text/event-stream", stream(reply))

        def send(self, status: int, content_type: str, body: bytes) -> None:
            self.send_response(status)
            self.send_header("Content-Type", content_type)
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            _ = self.wfile.write(body)

        @override
        def log_message(self, format: str, *args: object) -> None:
            pass

    return Handler


def main() -> None:
    port_file, requests_file, script_file, captures_dir = sys.argv[1:]
    script = parse_script(cast("Json", json.loads(Path(script_file).read_text())))
    server = ThreadingHTTPServer(
        ("127.0.0.1", 0), handler(script, Path(requests_file), Path(captures_dir))
    )
    # Written whole, then renamed, so a reader never sees half a port.
    partial = Path(port_file).with_suffix(".partial")
    _ = partial.write_text(str(server.server_address[1]))
    _ = partial.replace(port_file)
    server.serve_forever()


if __name__ == "__main__":
    main()
