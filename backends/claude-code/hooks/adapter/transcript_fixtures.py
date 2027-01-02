"""What the adapter tests share: transcript lines as Claude Code writes them,
one line per content block, every one with its model call's usage."""

import json
from collections.abc import Sequence
from pathlib import Path
from typing import cast

from agent_hook import Json, JsonObject

THINKING: JsonObject = {"type": "text", "text": "thinking aloud"}


def model_call(request_id: str, tokens: int, *blocks: JsonObject) -> list[JsonObject]:
    """A model call's lines, its usage split as Claude splits it."""
    usage: JsonObject = {
        "input_tokens": 3,
        "cache_read_input_tokens": tokens - 13,
        "cache_creation_input_tokens": 10,
        "output_tokens": 99,
    }
    return [assistant(request_id, usage, block) for block in blocks or [THINKING]]


def assistant(request_id: str, usage: JsonObject, block: Json) -> JsonObject:
    return {
        "type": "assistant",
        "requestId": request_id,
        "message": {"id": "msg_" + request_id, "usage": usage, "content": [block]},
    }


def bash(use_id: str, command: str) -> JsonObject:
    return {
        "type": "tool_use",
        "id": use_id,
        "name": "Bash",
        "input": {"command": command},
    }


def read(use_id: str) -> JsonObject:
    return {
        "type": "tool_use",
        "id": use_id,
        "name": "Read",
        "input": {"file_path": "/a"},
    }


def tool_result(use_id: str) -> JsonObject:
    return {
        "type": "user",
        "message": {"content": [{"type": "tool_result", "tool_use_id": use_id}]},
    }


def write_transcript(
    path: Path,
    lines: list[JsonObject],
    filler: int = 0,
    head: Sequence[JsonObject] = (),
) -> None:
    """Writes a transcript, after `filler` bytes of older lines when asked,
    and after `head`, its oldest lines, before even those."""
    path.parent.mkdir(parents=True, exist_ok=True)
    old = model_call("m0", 1_000, bash("toolu_00", "make old")) if filler else []
    text = "".join(json.dumps(line) + "\n" for line in [*head, *old])
    text += json.dumps({"type": "user", "pad": "x" * filler}) + "\n" if filler else ""
    _ = path.write_text(text + "".join(json.dumps(line) + "\n" for line in lines))


# ---- The lead's turn through a watchdog wait, as Claude Code 2.1.332 logs it ----


def prompt(at: str, text: str) -> JsonObject:
    """A person's prompt: a turn begins."""
    return {
        "type": "user",
        "message": {"role": "user", "content": text},
        "isSidechain": False,
        "promptId": "p1",
        "timestamp": at,
    }


def reply(at: str, text: str) -> JsonObject:
    """A model call's text, at the time Claude logged it."""
    return assistant(
        "msg_" + at, {"input_tokens": 3}, {"type": "text", "text": text}
    ) | {"timestamp": at}


def api_error(at: str, status: int | None) -> JsonObject:
    """One failed attempt of a request the watchdog retries, every key a real
    one had; `status` None as when no response came."""
    return {
        "type": "system",
        "subtype": "api_error",
        "level": "error",
        "error": {
            "message": f'{status} {{"type":"error","error":{{"type":"rate_limit_error"}}}}',
            "status": status,
            "requestId": "req_01",
            "formatted": f"{status} This request would exceed your account's rate limit.",
            "connection": None,
            "isNetworkDown": status is None,
            "rateLimits": {"rateLimitType": "five_hour", "resetsAt": 1796356200},
            "noResponse": None,
        },
        "retryInMs": 12708285,
        "retryAttempt": 1,
        "maxRetries": 300,
        "source": "request_retry",
        "timestamp": at,
        "uuid": "u-" + at,
        "isSidechain": False,
    }


def meta(at: str) -> JsonObject:
    """Text Claude adds to the turn as the user's, a skill's or a reminder."""
    return prompt(at, "<system-reminder>go on</system-reminder>") | {"isMeta": True}


# ---- What the person said, as Claude Code 2.1.357 logs it in an interactive session ----


def human(message_id: str, at: str, content: Json, origin: str = "human") -> JsonObject:
    """A message the person, or another `origin`, sent while the lead was idle."""
    return {
        "type": "user",
        "message": {"role": "user", "content": content},
        "uuid": message_id,
        "timestamp": at,
        "isSidechain": False,
        "origin": {"kind": origin},
        "promptSource": "typed",
    }


def queued(
    message_id: str, at: str, content: Json, origin: str = "human"
) -> JsonObject:
    """One sent while the lead worked, logged when the lead got it."""
    return {
        "type": "attachment",
        "attachment": {
            "type": "queued_command",
            "prompt": content,
            "source_uuid": message_id,
            "origin": {"kind": origin},
            "humanTurn": origin == "human",
        },
        "uuid": "attachment-" + message_id,
        "timestamp": at,
        "isSidechain": False,
    }


# An older turn that waited too, then the lead's last one: a skill's text, a
# wait of three 429s and a 401 that a reply ended, a tool's result, and a
# wait of two 529s the turn ended in. Attachments and noise in between.
WATCHDOG_TURN: list[JsonObject] = [
    prompt("2026-12-03T22:00:00.000Z", "fix the build"),
    api_error("2026-12-03T22:00:01.000Z", 429),
    reply("2026-12-03T22:00:31.000Z", "Fixed."),
    prompt("2026-12-04T00:18:11.144Z", "/engineer ship it"),
    meta("2026-12-04T00:18:11.150Z"),
    api_error("2026-12-04T00:18:11.717Z", 429),
    {"type": "attachment", "timestamp": "2026-12-04T00:18:20.000Z"},
    api_error("2026-12-04T00:18:41.717Z", 429),
    api_error("2026-12-04T00:19:11.717Z", 429),
    api_error("2026-12-04T03:50:00.760Z", 401),
    reply("2026-12-04T03:50:04.135Z", "Resuming."),
    tool_result("toolu_01"),
    reply("2026-12-04T03:51:00.000Z", "Shipped."),
    api_error("2026-12-04T03:52:00.000Z", 529),
    {"type": "data-flow-records"},
    api_error("2026-12-04T03:52:30.500Z", 529),
]


# ---- An agent's requests, every key that counts as Claude Code 2.1.332 logs it ----


def logged_call(
    request_id: str, at: str | None, usage: JsonObject, block: JsonObject
) -> JsonObject:
    """One content block of a request, at the time Claude logged it: with no
    time key when `at` is None."""
    line = assistant(request_id, usage, block)
    message: JsonObject = cast("JsonObject", line["message"]) | {
        "model": "claude-opus-5-5"
    }
    extra: JsonObject = {
        "message": message,
        "effort": "medium",
        "perTurnEffort": "medium",
        "isSidechain": True,
    }
    logged = line | extra
    return logged if at is None else logged | {"timestamp": at}


def full_usage(  # noqa: PLR0913 - one argument per count Claude logs
    fresh: int, read: int, written_5m: int, written_1h: int, output: int, thinking: int
) -> JsonObject:
    return {
        "input_tokens": fresh,
        "cache_creation_input_tokens": written_5m + written_1h,
        "cache_read_input_tokens": read,
        "output_tokens": output,
        "output_tokens_details": {"thinking_tokens": thinking},
        "service_tier": "standard",
        "cache_creation": {
            "ephemeral_1h_input_tokens": written_1h,
            "ephemeral_5m_input_tokens": written_5m,
        },
    }


# Two requests, the first logged over two lines, an API error's line Claude
# wrote itself between them, and a request logged with no time.
REQUESTS_TURN: list[JsonObject] = [
    logged_call(
        "req_01",
        "2026-12-16T15:03:54.223Z",
        full_usage(2, 13_863, 0, 34_033, 173, 20),
        THINKING,
    ),
    logged_call(
        "req_01",
        "2026-12-16T15:03:55.084Z",
        full_usage(2, 13_863, 0, 34_033, 173, 20),
        bash("toolu_01", "ls"),
    ),
    tool_result("toolu_01"),
    {
        "type": "assistant",
        "message": {
            "id": "msg_synthetic",
            "model": "<synthetic>",
            "usage": full_usage(0, 0, 0, 0, 0, 0),
            "content": [{"type": "text", "text": "API Error: 529"}],
        },
        "timestamp": "2026-12-16T15:03:56.000Z",
    },
    logged_call(
        "req_02",
        "2026-12-16T15:03:56.719Z",
        full_usage(2, 47_896, 18, 400, 79, 0),
        {"type": "text", "text": "Done."},
    ),
    logged_call("req_03", None, full_usage(1, 1, 1, 1, 1, 1), THINKING),
]
