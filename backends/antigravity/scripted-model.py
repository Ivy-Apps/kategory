"""A scripted stand-in for the Gemini API, so every check of this backend runs
agy offline and the same way every run. It proves the client, not how a real
model behaves.

Usage: scripted-model.py <port-file> <requests-file> <script-file>

It listens on a free loopback port and writes the port to <port-file> once it
accepts connections. It answers `POST ...:streamGenerateContent`
(https://ai.google.dev/api/generate-content#method:-models.streamgeneratecontent)
with one server-sent event.

The script, a JSON file:

    {"agents": [{"match": <text>, "turns": [<turn>, ...]}, ...]}

A request is of the first agent whose `match` is in its first user content,
which holds the agent's brief. Every role runs on the lead's model, so the
model says nothing. Only the first content counts: a later one can hold a
child's report, with another agent's words. Give each brief its own word, and
list the longer one first where one holds another.

A turn is one of:

    {"text": <text>}                 a final text: the agent's report
    {"tool": <name>, "args": {...}}  one tool call
    {"hang": true}                   no answer ever: a hung agent
    {"fail": <why>}                  a 400 naming why, which agy does not retry

The turn is the one at the count of tool calls the request holds. A text does
not count, so an agent asked again after its text gets that text again.

agy's spawn returns at once, and a child's report wakes its parent later. So
any turn may wait:

    "after": <text>                  until the agent was told the text, it gets
                                     the final text WAITING instead

"Told" is all it was sent: its brief, later messages and tool results. So the
text of `after` must not be in the brief it gives the child, as a spawn's result
may repeat that.

A text or a tool turn may add "prompt_tokens": <n>, its usage's prompt tokens.

A request with no agent or no turn gets a 400 naming it.

It appends each request to <requests-file>, one JSON object per line:

    {"model": <id>, "brief": <text of the first user content>,
     "system": <text>, "contents": [...], "tools": [...]}

`contents` and `tools` (its function declarations) are as agy sent them.

Copied from backends/opencode/scripted-model.py, as a backend may not import
another: the script format, its parser and the server. The API, the agent's
pick, the count of turns and `after` are this one's own.
"""

import itertools
import json
import sys
import threading
from collections.abc import Iterator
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
class After:
    """A turn that waits until its agent was told `text`."""

    text: str
    turn: Turn


@dataclass(frozen=True, slots=True)
class Agent:
    match: str
    turns: tuple[Turn | After, ...]


type Script = tuple[Agent, ...]

# Each kind of token a distinct non-zero count, so a check sees a swapped or
# dropped kind. Gemini counts cached tokens inside the prompt's, and thoughts
# beside the candidates'. So agy records 700 fresh input, 300 cached, 70 output.
# A turn's `prompt_tokens` replaces the 1000.
PROMPT_TOKENS = 1000
CACHED_TOKENS = 300
ANSWER_TOKENS = 50
THOUGHT_TOKENS = 20


def main() -> None:
    port_file, requests_file, script_file = sys.argv[1:]
    script = parse_script(cast("Json", json.loads(Path(script_file).read_text())))
    server = ThreadingHTTPServer(("127.0.0.1", 0), handler(script, Path(requests_file)))
    # Written whole, then renamed, so a reader never sees half a port.
    partial = Path(port_file).with_suffix(".partial")
    _ = partial.write_text(str(server.server_address[1]))
    _ = partial.replace(port_file)
    server.serve_forever()


def handler(script: Script, requests_file: Path) -> type[BaseHTTPRequestHandler]:
    # agy keeps the id of each answer as its transcript row's, the key of a
    # usage row: one used twice would lose a row.
    numbers = itertools.count(1)
    log_lock = threading.Lock()

    class Handler(BaseHTTPRequestHandler):
        def do_POST(self) -> None:
            request = cast(
                "Payload",
                json.loads(self.rfile.read(int(self.headers["Content-Length"]))),
            )
            row = json.dumps(logged(self.path, request))
            # Agents ask at the same time, and a row can be over 100 KB.
            with log_lock, requests_file.open("a") as requests:
                _ = requests.write(row + "\n")
            match answer(script, request):
                case Hang():
                    # Held until the server dies: its threads are daemons.
                    _ = threading.Event().wait()
                case Fail(why):
                    error = {
                        "code": 400,
                        "message": why,
                        "status": "INVALID_ARGUMENT",
                    }
                    self.send(
                        400, "application/json", json.dumps({"error": error}).encode()
                    )
                case (Text() | ToolCall()) as reply:
                    self.send(200, "text/event-stream", event(reply, next(numbers)))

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


def logged(path: str, request: Payload) -> Payload:
    """The request's row in the requests file."""
    return {
        "model": path.rpartition("/")[2].partition(":")[0],
        "brief": brief(request),
        "system": "".join(part_texts(request.get("systemInstruction"))),
        "contents": [*contents(request)],
        "tools": [
            declaration
            for tool in dicts(request.get("tools"))
            for declaration in dicts(tool.get("functionDeclarations"))
        ],
    }


def answer(script: Script, request: Payload) -> Turn:
    asked = brief(request)
    count = tool_calls(request)
    match next((agent for agent in script if agent.match in asked), None):
        case None:
            return Fail(f"no agent for the brief: {asked[:200]}")
        case Agent(match, turns) if count >= len(turns):
            return Fail(f"no turn for agent={match} tool_calls={count}")
        case Agent(turns=turns):
            match turns[count]:
                case After(text, turn):
                    was_told = any(text in given for given in told(request))
                    return turn if was_told else Text("WAITING", PROMPT_TOKENS)
                case turn:
                    return turn


def brief(request: Payload) -> str:
    """The text of the first user content. agy wraps the agent's brief in it."""
    users = (c for c in contents(request) if c.get("role") == "user")
    return "".join(part_texts(next(users, None)))


def tool_calls(request: Payload) -> int:
    """How often the agent called tools. Parallel calls are one content."""
    return sum(
        any("functionCall" in part for part in parts(content))
        for content in contents(request)
    )


def told(request: Payload) -> Iterator[str]:
    """Each text the agent was sent. agy may join a message to the tool result
    before it, and it gives a tool result the role `model`."""
    for content in contents(request):
        if content.get("role") == "user":
            yield from part_texts(content)
        for part in parts(content):
            yield from strings(part.get("functionResponse"))


def strings(value: Json) -> Iterator[str]:
    match value:
        case str():
            yield value
        case list():
            for item in value:
                yield from strings(item)
        case dict():
            for item in value.values():
                yield from strings(item)
        case _:
            pass


def contents(request: Payload) -> list[Payload]:
    return dicts(request.get("contents"))


def part_texts(content: Json) -> list[str]:
    return [
        text for part in parts(content) if isinstance(text := part.get("text"), str)
    ]


def parts(content: Json) -> list[Payload]:
    match content:
        case {"parts": listed}:
            return dicts(listed)
        case _:
            return []


def dicts(listed: Json) -> list[Payload]:
    match listed:
        case list():
            return [item for item in listed if isinstance(item, dict)]
        case _:
            return []


def event(reply: Text | ToolCall, number: int) -> bytes:
    """The turn as the stream's one event, a whole GenerateContentResponse."""
    part: Payload
    match reply:
        case Text(text, _):
            part = {"text": text}
        case ToolCall(name, arguments, _):
            part = {
                "functionCall": {
                    "id": f"call-{number}",
                    "name": name,
                    "args": arguments,
                }
            }
    response: Payload = {
        "candidates": [
            {
                "content": {"role": "model", "parts": [part]},
                "finishReason": "STOP",
                "index": 0,
            }
        ],
        "usageMetadata": {
            "promptTokenCount": reply.prompt_tokens,
            "cachedContentTokenCount": CACHED_TOKENS,
            "candidatesTokenCount": ANSWER_TOKENS,
            "thoughtsTokenCount": THOUGHT_TOKENS,
            "totalTokenCount": reply.prompt_tokens + ANSWER_TOKENS + THOUGHT_TOKENS,
        },
        "modelVersion": "scripted",
        "responseId": f"scripted-{number}",
    }
    return f"data: {json.dumps(response)}\r\n\r\n".encode()


def parse_script(raw: Json) -> Script:
    """The script file's agents; a malformed one fails at start."""
    match raw:
        case {"agents": list() as agents}:
            return tuple(parse_agent(agent) for agent in agents)
        case _:
            raise ValueError(f"not a script: {raw}")


def parse_agent(raw: Json) -> Agent:
    match raw:
        case {"match": str() as match, "turns": list() as turns, **rest} if not rest:
            return Agent(match, tuple(parse_step(turn) for turn in turns))
        case _:
            raise ValueError(f"not an agent: {raw}")


def parse_step(raw: Json) -> Turn | After:
    match raw:
        case {"after": str() as text, **turn}:
            return After(text, parse_turn(turn))
        case _:
            return parse_turn(raw)


def parse_turn(raw: Json) -> Turn:
    match raw:
        case {"text": str() as text, **rest}:
            return Text(text, prompt_tokens(rest))
        case {"tool": str() as name, "args": dict() as arguments, **rest}:
            return ToolCall(name, arguments, prompt_tokens(rest))
        case {"hang": True, **rest} if not rest:
            return Hang()
        case {"fail": str() as why, **rest} if not rest:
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


if __name__ == "__main__":
    main()
