"""The typed session's record, from hook payloads and a transcript shaped as
Claude Code 2.1.357 writes them; the flake check runs the session itself."""

import json
from pathlib import Path

import pytest
from interactive import QUEUED, TYPED, record
from model import Json, Payload

AT = "2027-01-02T09:00:00.000Z"


@pytest.mark.parametrize("origin", [{"kind": "human"}, {"kind": "person"}, None])
def test_the_record_shows_the_mark_each_typed_message_has(
    tmp_path: Path, origin: Json
) -> None:
    lead = tmp_path / "lead.jsonl"
    lines: list[Payload] = [
        {"type": "queue-operation", "content": QUEUED},
        {
            "type": "user",
            "uuid": "u1",
            "timestamp": AT,
            "origin": origin,
            "message": {"content": TYPED},
        },
        {
            "type": "attachment",
            "timestamp": AT,
            "attachment": {
                "type": "queued_command",
                "source_uuid": "u2",
                "origin": origin,
                "prompt": QUEUED,
            },
        },
    ]
    _ = lead.write_text("".join(json.dumps(line) + "\n" for line in lines))
    call: Payload = {
        "hook_event_name": "PreToolUse",
        "tool_name": "Bash",
        "transcript_path": str(lead),
    }
    marked: Payload = {"origin": origin, "has_id": True, "has_time": True}

    assert record([call, call | {"agent_id": "a1"}]) == {
        "said": [
            {"type": "user", "content": TYPED} | marked,
            {"type": "attachment", "content": QUEUED} | marked,
        ],
        "calls": [
            {
                "tool": "Bash",
                "names_an_agent": agent,
                "names_the_leads_transcript": True,
            }
            for agent in (False, True)
        ],
    }
