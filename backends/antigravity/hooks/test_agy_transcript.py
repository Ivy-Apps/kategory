"""agy_transcript.py reads agy's transcript as the hooks' texts and tokens."""

from datetime import UTC, datetime
from pathlib import Path

import pytest
from agent_hook import (
    ByHook,
    ContextSize,
    Effort,
    JsonObject,
    ModelId,
    Request,
    RequestId,
    known_count,
)
from agy_payloads import LEAD_ID, answer_row, result_row, transcript_log
from agy_protocol import conversation_id
from agy_transcript import (
    Answer,
    context_size,
    last_text,
    parse_answers,
    parse_messages,
    read_answers,
    requests,
    response_model,
)
from hypothesis import given
from hypothesis import strategies as st

LEAD = conversation_id(LEAD_ID)

USER_ROW: JsonObject = {"type": "USER_INPUT", "created_at": "2026-12-30T13:50:01Z"}

counts = st.integers(min_value=0, max_value=2_000_000)
answer_rows = st.builds(
    answer_row,
    step=st.integers(min_value=0, max_value=500),
    text=st.none() | st.text(),
    sent=counts,
    cached=counts,
    output=counts,
    ran_tool=st.booleans(),
)
logs = st.lists(answer_rows | st.builds(result_row, st.text()))


def answers(*rows: JsonObject) -> tuple[Answer, ...]:
    return parse_answers(LEAD, transcript_log(*rows))


def test_an_answer_is_a_request_with_its_tokens() -> None:
    row = answer_row(step=2, sent=700, cached=300, output=27)

    assert requests(answers(row)) == (
        Request(
            RequestId("resp-2"),
            datetime(2026, 12, 30, 13, 51, 39, tzinfo=UTC),
            ModelId("gemini-4-neon"),
            ByHook(Effort("high")),
            input=700,
            cache_read=300,
            cache_write=0,
            output=27,
        ),
    )


@pytest.mark.parametrize("unnamed", [{}, {"response_id": ""}])
def test_an_unnamed_response_is_known_by_its_step(unnamed: JsonObject) -> None:
    row = answer_row(step=7)
    del row["response_id"]

    (request,) = requests(answers(row | unnamed))

    assert request.id == f"{LEAD_ID}:7"


@pytest.mark.parametrize("untold", ["auto", ""])
def test_a_model_agy_does_not_tell_still_counts(untold: str) -> None:
    (request,) = requests(answers(answer_row() | {"model": untold}))

    assert (request.model, request.source) == ("auto", ByHook(None))


@pytest.mark.parametrize(
    ("models", "answering"),
    [
        ([], "running"),
        (["auto"], "running"),
        ([""], "running"),
        (["old-high", "new-low"], "new"),
        (["old-high", "auto"], "old"),
        (["old-high", ""], "old"),
    ],
)
def test_the_model_that_answered_is_the_newest_one_named(
    models: list[str], answering: str
) -> None:
    rows = [answer_row() | {"model": model} for model in models]

    assert response_model(answers(*rows), ModelId("running")) == answering


@given(logs)
def test_every_answer_is_counted_once_and_nothing_else(rows: list[JsonObject]) -> None:
    logged = [row for row in rows if row["type"] == "PLANNER_RESPONSE"]

    read = requests(answers(*rows))

    assert len(read) == len(logged)
    assert sum(each.input for each in read) == total(logged, "input_tokens")
    assert sum(each.cache_read for each in read) == total(logged, "cache_read_tokens")
    assert sum(each.output for each in read) == total(logged, "output_tokens")


def total(rows: list[JsonObject], key: str) -> int:
    return sum(known_count(row[key]) for row in rows)


@given(logs, st.data())
def test_a_line_still_being_written_waits_for_its_end(
    rows: list[JsonObject], data: st.DataObject
) -> None:
    log = transcript_log(*rows)
    cut = data.draw(st.integers(min_value=0, max_value=len(log)))
    written = log[:cut]
    rest = log[written.rfind(b"\n") + 1 :]

    assert parse_answers(LEAD, written) + parse_answers(LEAD, rest) == answers(*rows)


@pytest.mark.parametrize(
    ("rows", "text"),
    [
        ([], ""),
        ([answer_row(text="old"), answer_row(text="report\nline 2")], "report\nline 2"),
        ([answer_row(text="report"), result_row("a tool's result")], "report"),
        ([answer_row(text="old"), answer_row(text=None)], ""),
        ([answer_row(text="old"), answer_row(text=" \n")], " \n"),
    ],
)
def test_the_last_text_is_the_newest_answers(rows: list[JsonObject], text: str) -> None:
    assert last_text(answers(*rows)) == text


@pytest.mark.parametrize(
    ("rows", "size"),
    [
        ([], None),
        ([answer_row(sent=700, cached=300)], ContextSize(1000, None)),
        (
            [
                answer_row(sent=700, cached=300, ran_tool=True),
                answer_row(sent=900, cached=300, ran_tool=True),
                answer_row(sent=1000, cached=300, ran_tool=False),
                answer_row(sent=1100, cached=300, ran_tool=True),
            ],
            ContextSize(1400, 1200),
        ),
    ],
)
def test_the_context_is_compared_with_the_last_answer_a_hook_saw(
    rows: list[JsonObject], size: ContextSize | None
) -> None:
    assert context_size(answers(*rows)) == size


@pytest.mark.parametrize(
    "broken",
    [
        {"created_at": "yesterday"},
        {"created_at": "2026-12-30T13:51:39"},
        {"model": None},
        {"step_index": "2"},
        {"input_tokens": None},
        {"cache_read_tokens": -1},
        {"output_tokens": "27"},
        {"content": 1},
    ],
)
def test_an_answer_with_a_broken_field_is_refused(broken: JsonObject) -> None:
    with pytest.raises(ValueError, match=r"."):
        _ = answers(answer_row() | broken)


@pytest.mark.parametrize("line", [b"", b"{", b"[]", b"\xff"])
def test_a_whole_line_that_is_not_agys_is_refused(line: bytes) -> None:
    with pytest.raises(ValueError, match=r"."):
        _ = parse_answers(LEAD, line + b"\n")


@given(st.lists(answer_rows | st.sampled_from([USER_ROW, result_row("done")])))
def test_every_message_of_the_user_is_told_and_nothing_else(
    rows: list[JsonObject],
) -> None:
    times = parse_messages(transcript_log(*rows))

    assert times == (datetime(2026, 12, 30, 13, 50, 1, tzinfo=UTC),) * rows.count(
        USER_ROW
    )


def test_a_message_still_being_written_waits_for_its_end() -> None:
    assert parse_messages(transcript_log(USER_ROW)[:-1]) == ()


@pytest.mark.parametrize(
    "log",
    [
        b"[]\n",
        b"\xff\n",
        transcript_log(USER_ROW | {"created_at": "yesterday"}),
        transcript_log(USER_ROW | {"created_at": None}),
    ],
)
def test_a_message_that_is_not_agys_is_refused(log: bytes) -> None:
    with pytest.raises(ValueError, match=r"."):
        _ = parse_messages(log)


def test_a_transcript_is_read_from_its_file(tmp_path: Path) -> None:
    path = tmp_path / "transcript_full.jsonl"
    row = answer_row() | {"response_id": ""}
    _ = path.write_bytes(transcript_log(row))

    assert read_answers(LEAD, path) == answers(row)


def test_a_transcript_not_there_yet_holds_no_answers(tmp_path: Path) -> None:
    assert read_answers(LEAD, tmp_path / "transcript_full.jsonl") == ()
    assert read_answers(LEAD, None) == ()
