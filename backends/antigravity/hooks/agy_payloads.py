"""The payloads agy 1.6.5 gives a hook on stdin and the transcript it writes,
built as they were recorded, with made-up paths, and a run of the built
translator on them, alone or behind the wrapper: every test of the translator
draws on these."""

import json
import os
import shutil
import subprocess
from pathlib import Path
from typing import cast

from agent_hook import Json, JsonObject

LEAD_ID = "70f9de8f-fbc0-4467-bcfb-31d95df58a45"
CHILD_ID = "bf5d0ee2-0438-40d0-b239-33b0b4a04b0f"
SIBLING_ID = "74d49966-dccb-431e-ade7-9ce4ca92af6b"
CWD = "/work/project"
CALL = "c1"
MODEL = "gemini-4-neon-high"
LAUNCH = "00000000-0000-4000-8000-0000000000f1"
WRAPPER = Path(__file__).with_name("hook-wrapper.sh")
# codegen/tools.nix' shape and names, for the tests that run without a build.
# test_agy_hook.py holds it to the built table.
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


SHELL = pre_tool("run_command", {"CommandLine": "ls"})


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


def profile_config() -> JsonObject:
    """The config.json that antigravity-kategory deploys."""
    text = Path(os.environ["AGENT_HOOK_ANTIGRAVITY_CONFIG"]).read_text()
    return cast("JsonObject", json.loads(text))


def limit(field: str) -> int:
    """One of ../budget's sizes, by its name in config.json."""
    return cast("int", profile_config()[field])


def config(
    folder: Path,
    manifest: JsonObject | None = None,
    *,
    project_rules: bool = True,
    wake: Path | None = None,
) -> Path:
    """The profile's config.json with skills of the test's own: the profile's
    hooks, unless `manifest` holds others. Its wake would outlive the test, so
    there is none but the test's `wake`."""
    skills = folder / "skills"
    (skills / "engineer").mkdir(parents=True, exist_ok=True)
    own: JsonObject = {
        "skillsDir": str(skills),
        "projectRules": project_rules,
        "wake": str(wake or shutil.which("true")),
    }
    if manifest is not None:
        manifest_file = folder / "manifest.json"
        _ = manifest_file.write_text(json.dumps(manifest))
        own |= {"manifest": str(manifest_file)}
    file = folder / "config.json"
    _ = file.write_text(json.dumps(profile_config() | own))
    return file


def run_translator(
    config_file: Path,
    event: str,
    payload: str,
    role: str = "lead",
    launch: str = LAUNCH,
) -> subprocess.CompletedProcess[str]:
    """As the wrapper runs it, on the XDG_STATE_HOME of the test. Nobody then
    removes the notes it sent, as when the wrapper dies before it answers."""
    sent = str(config_file.with_name("sent"))
    return run([*translator(config_file, role, event), sent], payload, launch)


def run_hook(
    config_file: Path,
    event: str,
    payload: str,
    role: str = "lead",
    launch: str = LAUNCH,
) -> subprocess.CompletedProcess[str]:
    """The translator behind the wrapper, as a hook line runs it."""
    wrapper = [os.environ["ORACLE_BASH"], str(WRAPPER), "60", "5", "1048576"]
    return run([*wrapper, *translator(config_file, role, event)], payload, launch)


def translator(config_file: Path, role: str, event: str) -> list[str]:
    return [os.environ["AGENT_HOOK_ANTIGRAVITY"], str(config_file), role, event]


def run(argv: list[str], payload: str, launch: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        argv,
        input=payload,
        env=os.environ | {"KATEGORY_LAUNCH_ID": launch},
        capture_output=True,
        text=True,
        check=False,
    )


def answered(
    config_file: Path, payload: JsonObject, role: str = "lead", launch: str = LAUNCH
) -> JsonObject:
    done = run_hook(
        config_file, str(payload["hookEventName"]), json.dumps(payload), role, launch
    )
    assert (done.returncode, done.stderr) == (0, ""), done.stderr
    return cast("JsonObject", json.loads(done.stdout))


def told(config_file: Path, own: str = LEAD_ID, launch: str = LAUNCH) -> list[str]:
    """What the next model request of `own` is given."""
    role = "lead" if own == LEAD_ID else "reviewer"
    # Not its first: that would start a child again.
    given = answered(config_file, invocation(own, number=1, steps=1), role, launch)
    return injected(given)


def injected(answer: JsonObject) -> list[str]:
    """The texts of a PreInvocation's answer."""
    steps = cast("list[dict[str, dict[str, str]]]", answer.get("injectSteps", []))
    return [step["systemMessage"]["systemMessage"] for step in steps]
