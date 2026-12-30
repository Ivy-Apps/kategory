"""The payloads agy 1.6.5 gives a hook on stdin and the transcript it writes,
built as they were recorded, with made-up paths: every test of the translator
draws on these."""

import json

from agent_hook import Json, JsonObject

LEAD_ID = "70f9de8f-fbc0-4467-bcfb-31d95df58a45"
CHILD_ID = "bf5d0ee2-0438-40d0-b239-33b0b4a04b0f"
SIBLING_ID = "74d49966-dccb-431e-ade7-9ce4ca92af6b"
CWD = "/work/project"
CALL = "c1"
MODEL = "gemini-4-neon-high"
# codegen/tools.nix' shape and names.
TOOL_TABLE: JsonObject = {
    "shell": ["run_command"],
    "read": ["read_file"],
    "edit": ["edit_file"],
    "write": ["write_file"],
    "web": ["search_web"],
    "delegate": ["invoke_subagent"],
    "skill": [],
    "handback": [],
    "stopAgent": ["manage_subagents"],
    "continueAgent": ["send_message"],
}


def native(event: str, own: str = LEAD_ID, **fields: Json) -> JsonObject:
    """A native event's payload, the lead's unless `own` is another."""
    brain = f"/home/user/.agy/antigravity-cli/brain/{own}"
    common: JsonObject = {
        "artifactDirectoryPath": brain,
        "conversationId": own,
        "cwd": CWD,
        "hookEventName": event,
        "lastUserInput": "go" if own == LEAD_ID else "",
        "modelName": MODEL,
        "rootConversationId": LEAD_ID,
        "transcriptPath": f"{brain}/.system_generated/logs/transcript_full.jsonl",
        "workspacePaths": [CWD],
    }
    return common | fields


def session_start(own: str = LEAD_ID) -> JsonObject:
    return native("SessionStart", own)


def invocation(
    own: str = LEAD_ID, number: int = 0, steps: int = 0, event: str = "PreInvocation"
) -> JsonObject:
    return native(event, own, invocationNum=number, initialNumSteps=steps)


def pre_tool(
    name: str, args: JsonObject, own: str = LEAD_ID, call: str = CALL
) -> JsonObject:
    tool_call: JsonObject = {"id": call, "name": name, "args": args}
    return native("PreToolUse", own, stepIdx=3, toolCall=tool_call)


def post_tool(
    name: str,
    args: JsonObject,
    result: str = "",
    error: str = "",
    own: str = LEAD_ID,
) -> JsonObject:
    called: JsonObject = {
        "hookEventName": "PostToolUse",
        "result": result,
        "error": error,
    }
    return pre_tool(name, args, own) | called


def spawn_result(child: str = CHILD_ID) -> str:
    log = (
        f"file:///home/user/.agy/brain/{child}/.system_generated/logs/transcript.jsonl"
    )
    return (
        f'Created the following subagent:\n{{\n  "conversationId":  "{child}",\n'
        f'  "logAbsoluteUri":  "{log}"\n}}\nThe subagent will send you a message.'
    )


def stop(
    own: str = LEAD_ID,
    reason: str = "NO_TOOL_CALL",
    error: str = "",
    *,
    idle: bool = True,
    continuing: bool = False,
) -> JsonObject:
    return native(
        "Stop",
        own,
        terminationReason=reason,
        error=error,
        fullyIdle=idle,
        continuationActive=continuing,
        executionNum=int(continuing),
    )


def prompt_submit(prompt: str) -> JsonObject:
    """The portable event: snake_case, and only these keys."""
    return {
        "cwd": CWD,
        "hook_event_name": "UserPromptSubmit",
        "prompt": prompt,
        "session_id": LEAD_ID,
    }


def answer_row(  # noqa: PLR0913 - each a fact of the row a test sets
    *,
    step: int = 2,
    text: str | None = "done",
    sent: int = 700,
    cached: int = 300,
    output: int = 27,
    ran_tool: bool = False,
) -> JsonObject:
    """The transcript's row of a model's answer. `sent` leaves out `cached`; a
    row has no content or no tool_calls key when there is none."""
    call: JsonObject = {"name": "run_command", "args": {"CommandLine": "true"}}
    content: JsonObject = {} if text is None else {"content": text}
    calls: JsonObject = {"tool_calls": [call]} if ran_tool else {}
    row: JsonObject = {
        "step_index": step,
        "source": "MODEL",
        "type": "PLANNER_RESPONSE",
        "status": "DONE",
        "created_at": "2026-12-30T13:51:39Z",
        "model": MODEL,
        "input_tokens": sent,
        "cache_read_tokens": cached,
        "output_tokens": output,
        "response_id": f"resp-{step}",
    }
    return row | content | calls


def result_row(result: str) -> JsonObject:
    """The transcript's row of a tool's result."""
    return {
        "step_index": 3,
        "source": "MODEL",
        "type": "GENERIC",
        "status": "DONE",
        "exit_code": 0,
        "created_at": "2026-12-30T13:51:39Z",
        "content": result,
    }


def transcript_log(*rows: JsonObject) -> bytes:
    return "".join(json.dumps(row, ensure_ascii=False) + "\n" for row in rows).encode()
