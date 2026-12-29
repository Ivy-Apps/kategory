"""What capture.py makes of the requests a session sent. The run itself needs
the real `claude`: default.nix's `captures`, which `probe-agents-hooks` builds."""

import pytest
from capture import (
    CaptureError,
    FlowSkill,
    Lead,
    Name,
    PlainLead,
    Role,
    Skill,
    answer,
    brief,
    capture,
    first_request,
    sent,
)
from hypothesis import given
from hypothesis import strategies as st
from model import ALLOW, Json, Payload, Text, ToolUse

ENGINEER, CHECKER = Role("engineer"), Role("checker")
BASH: Json = {"name": "Bash", "description": "Runs", "input_schema": {"type": "object"}}


def text(content: str) -> Json:
    return {"type": "text", "text": content}


def request(*blocks: Json, **extra: Json) -> Payload:
    """A conversation's first request, its user message holding `blocks`."""
    return {
        "system": [text("You are Claude Code.")],
        "messages": [{"role": "user", "content": [*blocks]}],
        "tools": [BASH],
        **extra,
    }


def child(role: Role) -> Payload:
    """A spawned role's: it quotes its lead's prompt, and ends its own in a
    newline."""
    return request(
        text(f"<system-reminder>\n  {brief(PlainLead())}\n</system-reminder>"),
        text(f"{brief(role)}\n"),
    )


def answered(asked: Payload, *turns: str) -> Payload:
    """The same conversation after each turn and what the client said to it."""
    history = asked["messages"]
    assert isinstance(history, list)
    later: list[Json] = []
    for turn in turns:
        later.append({"role": "assistant", "content": [text(turn)]})
        later.append({"role": "user", "content": "Hand back your report."})
    return {**asked, "messages": [*history, *later]}


def classifier(role: Role) -> Payload:
    """Auto mode's question about the role's spawn: it offers no tools."""
    return request(text(brief(role)), text("Answer <severity>N</severity>."), tools=[])


def test_a_request_becomes_a_capture_with_one_entry_per_block() -> None:
    asked: Payload = {
        "system": [text("billing"), text("role text")],
        "messages": [
            {
                "role": "user",
                "content": [
                    text("context"),
                    {"type": "tool_result", "content": [text("a"), text("b")]},
                ],
            },
            {"role": "system", "content": "hook line"},
        ],
        "tools": [BASH],
        "metadata": {"user_id": "random"},
    }

    assert capture("claude-factory", CHECKER, asked) == {
        "flavor": "claude-factory",
        "name": "role/checker",
        "system": ["billing", "role text"],
        "messages": [
            {"role": "user", "text": "context"},
            {"role": "user", "text": "a\nb"},
            {"role": "system", "text": "hook line"},
        ],
        "tools": [
            {"name": "Bash", "description": "Runs", "schema": {"type": "object"}}
        ],
        "sent": [{"owner": "brief", "text": brief(CHECKER)}],
    }


def test_a_block_with_no_text_fails() -> None:
    with pytest.raises(CaptureError, match="image"):
        _ = capture("claude-factory", CHECKER, request({"type": "image"}))


@given(st.lists(st.lists(st.text(), max_size=4), max_size=4))
def test_every_block_is_kept_in_order(contents: list[list[str]]) -> None:
    asked = request(
        messages=[
            {"role": "user", "content": [text(block) for block in blocks]}
            for blocks in contents
        ]
    )

    shown = capture("claude-factory", CHECKER, asked)["messages"]

    assert shown == [
        {"role": "user", "text": block} for blocks in contents for block in blocks
    ]


RUN: list[Payload] = [
    request(text(brief(PlainLead()))),
    classifier(ENGINEER),
    child(ENGINEER),
    answered(child(ENGINEER), "done"),
    answered(request(text(brief(PlainLead()))), "spawn"),
    child(CHECKER),
    request(text(f"<command-args>{brief(FlowSkill('engineer'))}</command-args>")),
    request(text(brief(Lead("engineer")))),
]


@given(st.permutations(RUN))
def test_each_name_finds_its_own_first_request_in_any_order(
    requests: list[Payload],
) -> None:
    wanted: list[tuple[Name, Payload]] = [
        (PlainLead(), RUN[0]),
        (ENGINEER, RUN[2]),
        (CHECKER, RUN[5]),
        (FlowSkill("engineer"), RUN[6]),
        (Lead("engineer"), RUN[7]),
    ]

    assert [first_request(requests, name) for name, _ in wanted] == [
        found for _, found in wanted
    ]


@pytest.mark.parametrize("copies", [0, 2])
def test_a_name_without_exactly_one_first_request_fails_naming_it(copies: int) -> None:
    requests = [child(ENGINEER), *[child(CHECKER)] * copies]

    with pytest.raises(CaptureError, match=f"role/checker: {copies} "):
        _ = first_request(requests, CHECKER)


@pytest.mark.parametrize(
    ("name", "owners"),
    [
        (ENGINEER, ["kernel", "brief"]),
        (CHECKER, ["brief"]),
        (PlainLead(), ["brief"]),
        (Lead("engineer"), ["brief"]),
        (FlowSkill("engineer"), ["kernel", "brief"]),
        (FlowSkill("chief"), ["kernel", "brief", "brief"]),
        (Skill("qa"), ["brief"]),
        (Skill("grilling"), ["brief", "brief"]),
    ],
)
def test_sent_names_who_adds_each_text(name: Name, owners: list[str]) -> None:
    added = [entry for entry in sent(name) if isinstance(entry, dict)]

    assert [entry["owner"] for entry in added] == owners
    assert brief(name) in [entry["text"] for entry in added]


@pytest.mark.parametrize("name", [FlowSkill("chief"), Skill("grilling")])
def test_a_skill_with_no_placeholder_is_sent_its_arguments_line(name: Name) -> None:
    assert sent(name)[-1] == {"owner": "brief", "text": f"ARGUMENTS: {brief(name)}"}


def test_the_plain_lead_spawns_each_role_in_its_turn_then_ends() -> None:
    lead = request(text(brief(PlainLead())))
    conversation = [lead, answered(lead, "one"), answered(lead, "one", "two")]

    turns = [answer([ENGINEER, CHECKER], asked) for asked in conversation]

    match turns:
        case [
            ToolUse("Agent", {"subagent_type": "engineer", "prompt": first}),
            ToolUse("Agent", {"subagent_type": "checker", "prompt": second}),
            Text(),
        ]:
            assert (first, second) == (brief(ENGINEER), brief(CHECKER))
        case other:
            raise AssertionError(other)


def test_a_spawned_role_spawns_nothing() -> None:
    assert isinstance(answer([ENGINEER], child(ENGINEER)), Text)


def test_a_roles_spawn_is_allowed() -> None:
    assert answer([ENGINEER], classifier(ENGINEER)) == ALLOW
