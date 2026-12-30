"""The model's answers in agy 1.6.5's `transcript_full.jsonl`, one JSON object
per line: the last text, the tokens and the context size, which no hook payload
holds. Never its sibling `transcript.jsonl`, which cuts long texts.

    read_answers(ConversationId, Path | None) -> tuple[Answer, ...]
    parse_answers(ConversationId, log: bytes) -> tuple[Answer, ...]

Both give the conversation's answers, oldest first, and raise ValueError on a
whole line that is not agy's. agy makes a child's file after its first
PreInvocation, so a missing one holds no answers.

    parse_messages(log: bytes) -> tuple[datetime, ...]

When the user sent each message. It raises as those two do. A child has none:
agy gives it its brief as a system message.

    last_text(answers) -> str                      "" when there is none
    requests(answers) -> tuple[Request, ...]       one per answer
    response_model(answers, running) -> ModelId | None
    context_size(answers) -> ContextSize | None    None before the first answer
"""

from collections.abc import Sequence
from dataclasses import dataclass
from datetime import datetime
from pathlib import Path

from agent_hook import (
    ByHook,
    ContextSize,
    Json,
    JsonObject,
    ModelId,
    Request,
    RequestId,
    as_str,
    known_count,
    parse_json,
)
from agy_protocol import ConversationId, split_model


@dataclass(frozen=True, slots=True)
class Answer:
    """One model request's answer. `text` is "" when it only called tools."""

    text: str
    ran_tool: bool
    request: Request


def read_answers(
    conversation: ConversationId, transcript: Path | None
) -> tuple[Answer, ...]:
    if transcript is None:
        return ()
    try:
        log = transcript.read_bytes()
    except FileNotFoundError:
        return ()
    return parse_answers(conversation, log)


def parse_answers(conversation: ConversationId, log: bytes) -> tuple[Answer, ...]:
    return tuple(
        answer
        for line in whole_lines(log)
        if (answer := parse_line(conversation, line)) is not None
    )


def parse_messages(log: bytes) -> tuple[datetime, ...]:
    return tuple(
        parse_time(as_str(row.get("created_at")))
        for row in map(parse_row, whole_lines(log))
        if row.get("type") == "USER_INPUT"
    )


def whole_lines(log: bytes) -> tuple[str, ...]:
    """What follows the last newline is a line agy still writes: left out. It
    may end inside a character, so the log is split before it is decoded."""
    *lines, _ = log.split(b"\n")
    return tuple(line.decode() for line in lines)


def last_text(answers: Sequence[Answer]) -> str:
    """The newest answer's own text, never an older one's."""
    return answers[-1].text if answers else ""


def requests(answers: Sequence[Answer]) -> tuple[Request, ...]:
    return tuple(answer.request for answer in answers)


def response_model(
    answers: Sequence[Answer], running: ModelId | None
) -> ModelId | None:
    """The model of the newest answer that names one. `running` is the
    payload's, for when none does."""
    models = (answer.request.model for answer in reversed(answers))
    return next((model for model in models if split_model(model) is not None), running)


def context_size(answers: Sequence[Answer]) -> ContextSize | None:
    match answers:
        case [*older, newest]:
            previous = next(
                (sent(answer.request) for answer in reversed(older) if answer.ran_tool),
                None,
            )
            return ContextSize(sent(newest.request), previous)
        case _:
            return None


def sent(request: Request) -> int:
    return request.input + request.cache_read


def parse_line(conversation: ConversationId, line: str) -> Answer | None:
    """None for a line that is no answer, such as a tool's result, whose source
    is the model too."""
    match parse_row(line):
        case {"type": "PLANNER_RESPONSE"} as row:
            return Answer(
                as_str(row.get("content", "")),
                bool(row.get("tool_calls")),
                parse_request(conversation, row),
            )
        case _:
            return None


def parse_row(line: str) -> JsonObject:
    match parse_json(line):
        case dict() as row:
            return row
        case _:
            raise ValueError("a transcript line is not a JSON object")


def parse_time(text: str) -> datetime:
    """Whole seconds, in UTC."""
    return datetime.strptime(text, "%Y-%m-%dT%H:%M:%S%z")


def parse_request(conversation: ConversationId, row: JsonObject) -> Request:
    """agy's `input_tokens` leaves out the cached ones and its `output_tokens`
    holds the thinking, as `Request` wants them. It counts neither the thinking
    nor the cache's writes on their own."""
    match row:
        case {"step_index": int(step), "created_at": str(time), "model": str(name)}:
            # Its tokens count all the same when agy does not tell the model, and
            # a request must name one: agy's own word for that.
            model, effort = split_model(name) or (ModelId("auto"), None)
            return Request(
                request_id(conversation, step, row.get("response_id")),
                parse_time(time),
                model,
                ByHook(effort),
                input=known_count(row.get("input_tokens")),
                cache_read=known_count(row.get("cache_read_tokens")),
                cache_write=0,
                output=known_count(row.get("output_tokens")),
            )
        case _:
            raise ValueError("an answer lacks its step, time or model")


def request_id(conversation: ConversationId, step: int, response: Json) -> RequestId:
    """Unique over all conversations. Not every endpoint names its responses."""
    match response:
        case str() if response:
            return RequestId(response)
        case _:
            return RequestId(f"{conversation}:{step}")
