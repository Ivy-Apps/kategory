"""The built translator with small hooks of our own: what reaches them, what
agy is answered and what waits for the next model request."""

import json
import os
import subprocess
from collections.abc import Callable
from pathlib import Path
from tempfile import TemporaryDirectory
from typing import cast

import pytest
from agent_hook import Json, JsonObject
from agy_payloads import (
    CHILD_ID,
    CWD,
    LEAD_ID,
    SIBLING_ID,
    answer_row,
    answered,
    config,
    invocation,
    post_tool,
    pre_tool,
    prompt_submit,
    run_translator,
    session_start,
    spawn_result,
    stop,
    told,
    transcript_log,
)
from hook_programs import RECORD, declared
from hypothesis import given
from hypothesis import strategies as st
from json_strategies import json_values

WRAPPER = Path(__file__).with_name("hook-wrapper.sh")
DENY_WITH_EVENT = "import json, sys; e = json.load(sys.stdin); del e['harness']; print(json.dumps({'decision': 'deny', 'reason': json.dumps(e)}))"
TELL_EVENT = "import json, sys; e = json.load(sys.stdin); print(json.dumps({'context': e['event']}))"
NEXT_LAUNCH = "00000000-0000-4000-8000-0000000000f2"

type Hooks = Callable[[JsonObject], Path]


@pytest.fixture(autouse=True)
def own_state_home(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path / "state-home"))


@pytest.fixture
def hooks(tmp_path: Path) -> Hooks:
    return lambda manifest: with_hooks(tmp_path, manifest)


def with_hooks(folder: Path, manifest: JsonObject, *, rules: bool = True) -> Path:
    file = folder / "manifest.json"
    _ = file.write_text(json.dumps(manifest))
    return config(folder, file, project_rules=rules)


def recording(file: Path) -> list[Json]:
    entry = declared("record", None, RECORD)
    command = [*cast("list[Json]", entry["command"]), str(file)]
    told_file: JsonObject = {"command": command}
    return [entry | told_file]


def recorded(file: Path) -> list[JsonObject]:
    return [json.loads(line) for line in file.read_text().splitlines()]


def wrapped(
    config_file: Path, payload: str, scratch: Path
) -> subprocess.CompletedProcess[str]:
    """A PreToolUse through the wrapper, as agy gets it."""
    argv = ["bash", str(WRAPPER), "60", "5", "1048576"]
    program = [os.environ["AGENT_HOOK_ANTIGRAVITY"], str(config_file)]
    return subprocess.run(
        [*argv, *program, "lead", "PreToolUse"],
        input=payload,
        env=os.environ | {"XDG_STATE_HOME": str(scratch)},
        capture_output=True,
        text=True,
        check=False,
    )


SHELL = pre_tool("run_command", {"CommandLine": "ls"})


# ---- A deny is never lost, a fault never allows ------------------------------


# The hook contract takes no blank reason: a deny without one is a broken hook.
@given(
    reason=st.text(min_size=1, max_size=60).filter(str.strip),
    times=st.sampled_from([1, 5, 9_000]),
)
def test_any_deny_is_still_that_deny_behind_the_wrapper(
    reason: str, times: int
) -> None:
    with TemporaryDirectory() as name:
        folder = Path(name)
        said = folder / "said.json"
        _ = said.write_text(json.dumps({"decision": "deny", "reason": reason * times}))
        deny = declared("no", None, f"print(open({str(said)!r}).read())")

        done = wrapped(
            with_hooks(folder, {"beforeTool": [deny]}), json.dumps(SHELL), folder
        )

    answer = cast("dict[str, str]", json.loads(done.stdout))
    assert (done.returncode, answer["decision"]) == (0, "deny")
    given_back = answer["reason"]
    assert (reason * times).startswith(given_back)
    whole = len((reason * times).encode()) <= 48_000
    assert given_back == reason * times if whole else len(given_back.encode()) > 47_996


BROKEN_FIELDS = [
    "hookEventName",
    "conversationId",
    "rootConversationId",
    "cwd",
    "transcriptPath",
    "modelName",
    "toolCall",
]


def with_field(field: str, value: Json) -> str:
    return json.dumps(SHELL | {field: value})


CUT_OFF = st.integers(0, len(json.dumps(SHELL)) - 1).map(
    lambda length: json.dumps(SHELL)[:length]
)
WRONG_FIELD = st.builds(
    with_field,
    st.sampled_from(BROKEN_FIELDS),
    st.none() | st.integers() | st.lists(json_values, max_size=2),
)


@given(broken=CUT_OFF | WRONG_FIELD)
def test_no_broken_payload_is_allowed(broken: str) -> None:
    with TemporaryDirectory() as name:
        folder = Path(name)

        done = wrapped(with_hooks(folder, {}), broken, folder)

    assert (done.returncode, done.stdout) == (1, "")


def test_a_payload_of_another_event_is_refused(hooks: Hooks) -> None:
    done = run_translator(hooks({}), "PreToolUse", json.dumps(stop()))

    assert (done.returncode, done.stdout) == (1, "")


# ---- Differential: the same call through Claude Code's adapter ---------------


@pytest.mark.parametrize(
    ("claude_call", "agy_call"),
    [
        (("Edit", {"file_path": "/w/a"}), ("edit_file", {"Path": "/w/a"})),
        (("Write", {"file_path": "/w/a"}), ("write_file", {"Path": "/w/a"})),
        (
            ("Read", {"file_path": "/w/a", "limit": 50}),
            ("read_file", {"Path": "/w/a", "EndLine": 50}),
        ),
        (
            ("Bash", {"command": "ls", "run_in_background": True}),
            ("run_command", {"CommandLine": "ls"}),
        ),
    ],
)
@pytest.mark.parametrize("own", [LEAD_ID, CHILD_ID])
def test_the_same_call_is_the_same_event_as_in_claude_code(
    hooks: Hooks,
    tmp_path: Path,
    own: str,
    claude_call: tuple[str, JsonObject],
    agy_call: tuple[str, JsonObject],
) -> None:
    config_file = hooks({"beforeTool": [declared("echo", None, DENY_WITH_EVENT)]})
    child = own == CHILD_ID
    payload = pre_tool(*agy_call, own=own)
    claude_payload: JsonObject = {
        "session_id": LEAD_ID,
        "cwd": CWD,
        "hook_event_name": "PreToolUse",
        "tool_name": claude_call[0],
        "tool_input": claude_call[1],
        "tool_use_id": "c1",
        "transcript_path": payload["transcriptPath"],
    }
    claude_payload |= {"agent_id": own, "agent_type": "reviewer"} if child else {}

    ours = answered(config_file, payload, "reviewer" if child else "lead")
    claude = subprocess.run(
        [
            os.environ["AGENT_HOOK_CLAUDE"],
            os.environ["AGENT_HOOK_CLAUDE_TOOLS"],
            str(tmp_path / "manifest.json"),
        ],
        input=json.dumps(claude_payload),
        capture_output=True,
        text=True,
        check=True,
    )

    said = cast("dict[str, dict[str, str]]", json.loads(claude.stdout))
    theirs = said["hookSpecificOutput"]["permissionDecisionReason"]
    event = cast("dict[str, Json]", json.loads(cast("str", ours["reason"])))
    # agy's own argument that has no neutral name stays beside the others.
    given_input = cast("JsonObject", event["input"])
    named = {key: value for key, value in given_input.items() if key != "EndLine"}
    assert event | {"input": named} == json.loads(theirs)


# ---- Starts, notes, resume ---------------------------------------------------


def test_a_new_launch_resumes_the_lead_once(hooks: Hooks) -> None:
    config_file = hooks({"sessionStart": [declared("start", None, TELL_EVENT)]})
    _ = answered(config_file, session_start())
    assert told(config_file) == ["sessionStart"]

    assert told(config_file) == []
    assert told(config_file, launch=NEXT_LAUNCH) == ["sessionStart"]
    assert told(config_file, launch=NEXT_LAUNCH) == []


def test_a_typed_skill_is_told_and_printed_nowhere(hooks: Hooks) -> None:
    config_file = hooks({"promptExpansion": [declared("begin", None, TELL_EVENT)]})

    done = run_translator(
        config_file, "UserPromptSubmit", json.dumps(prompt_submit("/engineer x"))
    )

    assert (done.returncode, done.stdout, done.stderr) == (0, "", "")
    assert told(config_file) == ["promptExpansion"]


def test_a_child_starts_with_its_spawns_prompt(hooks: Hooks, tmp_path: Path) -> None:
    seen = tmp_path / "seen"
    messages = tmp_path / "brain" / ".system_generated" / "messages"
    messages.mkdir(parents=True)
    source: JsonObject = {"tool": {"toolCall": {"name": "invoke_subagent"}}}
    spawn: JsonObject = {"content": "Review it", "sourceMetadata": source}
    _ = (messages / "a.json").write_text(json.dumps(spawn))
    transcript = messages.parent / "logs" / "transcript_full.jsonl"

    _ = answered(
        hooks({"agentStart": recording(seen)}),
        session_start(CHILD_ID) | {"transcriptPath": str(transcript)},
        "reviewer",
    )

    agent = {"id": CHILD_ID, "role": "reviewer", "prompt": "Review it"}
    assert [event["agent"] for event in recorded(seen)] == [agent]


# ---- Messages to a parent ----------------------------------------------------


def message(to: str) -> JsonObject:
    return pre_tool("send_message", {"Recipient": to, "Message": "m"}, CHILD_ID)


def test_a_child_cannot_message_its_parent(hooks: Hooks, tmp_path: Path) -> None:
    seen = tmp_path / "seen"
    config_file = hooks({"toolDenied": recording(seen)})
    spawn = post_tool("invoke_subagent", {"TypeName": "reviewer"}, spawn_result())
    _ = answered(config_file, spawn)

    refused = answered(config_file, message(LEAD_ID), "reviewer")

    assert refused["decision"] == "deny"
    assert "last message" in cast("str", refused["reason"])
    denier = {"type": "guard", "hook": "antigravity-parent"}
    assert [event["denier"] for event in recorded(seen)] == [denier]
    assert answered(config_file, message(SIBLING_ID), "reviewer") == {
        "decision": "allow"
    }


def test_while_its_parent_is_unknown_a_child_messages_known_children_only(
    hooks: Hooks,
) -> None:
    config_file = hooks({})
    for each in (CHILD_ID, SIBLING_ID):
        _ = answered(config_file, session_start(each), "reviewer")

    assert answered(config_file, message(LEAD_ID), "reviewer")["decision"] == "deny"
    assert answered(config_file, message(SIBLING_ID), "reviewer")["decision"] == "allow"


@pytest.mark.parametrize("parent_known", [True, False])
def test_a_child_messages_a_finished_child(
    hooks: Hooks, tmp_path: Path, *, parent_known: bool
) -> None:
    log = tmp_path / "log.jsonl"
    _ = log.write_bytes(transcript_log(answer_row(text="READY x")))
    config_file = hooks({})
    for each in (CHILD_ID, SIBLING_ID):
        _ = answered(config_file, session_start(each), "reviewer")
    if parent_known:
        spawn = post_tool("invoke_subagent", {"TypeName": "reviewer"}, spawn_result())
        _ = answered(config_file, spawn)

    end = stop(SIBLING_ID) | {"transcriptPath": str(log)}
    assert answered(config_file, end, "reviewer") == {}

    assert answered(config_file, message(SIBLING_ID), "reviewer") == {
        "decision": "allow"
    }


# ---- The project's rules -----------------------------------------------------


def python_rule(project: Path) -> Path:
    rule = project / ".claude" / "rules" / "py.md"
    rule.parent.mkdir(parents=True)
    _ = rule.write_text("---\npaths:\n  - '**/*.py'\n---\nTYPES")
    return rule


def read_in(project: Path) -> JsonObject:
    args: JsonObject = {"Path": str(project / "a.py")}
    return post_tool("read_file", args, "x") | {"cwd": str(project)}


@pytest.mark.parametrize("rules", [True, False])
def test_a_rule_is_given_once_and_only_where_rules_are_on(
    tmp_path: Path, *, rules: bool
) -> None:
    project = tmp_path / "project"
    rule = python_rule(project)
    config_file = with_hooks(tmp_path, {}, rules=rules)

    _ = answered(config_file, read_in(project))
    _ = answered(config_file, read_in(project))
    given_text = told(config_file)
    _ = answered(config_file, read_in(project))

    text = f"<system-reminder>\nInstructions from: {rule}\nTYPES\n</system-reminder>"
    assert given_text == ([text] if rules else [])
    assert told(config_file) == []


def test_a_rule_whose_marker_cannot_be_written_is_still_given(
    tmp_path: Path,
) -> None:
    project = tmp_path / "project"
    _ = python_rule(project)
    config_file = with_hooks(tmp_path, {})
    # A file where the markers' folder goes.
    markers = tmp_path / "state-home" / "kategory-antigravity" / "rules"
    markers.parent.mkdir(parents=True)
    _ = markers.write_text("")

    done = run_translator(config_file, "PostToolUse", json.dumps(read_in(project)))

    assert done.returncode == 1
    assert ["TYPES" in text for text in told(config_file)] == [True]


@pytest.mark.parametrize(("size", "named"), [(24_000, False), (24_001, True)])
def test_a_project_file_agy_cuts_is_named_at_the_start(
    hooks: Hooks, tmp_path: Path, size: int, *, named: bool
) -> None:
    long = tmp_path / "CLAUDE.md"
    _ = long.write_bytes(b"a" * size)
    config_file = hooks({})

    _ = answered(config_file, session_start() | {"cwd": str(tmp_path)})

    assert [str(long) in text for text in told(config_file)] == [True] * named


# ---- The transcript ----------------------------------------------------------


def test_a_stop_with_an_unreadable_transcript_ends_as_an_error(
    hooks: Hooks, tmp_path: Path
) -> None:
    seen, broken = tmp_path / "seen", tmp_path / "log.jsonl"
    _ = broken.write_text("no json\n")
    config_file = hooks({"agentError": recording(seen), "agentStop": recording(seen)})

    end = stop(CHILD_ID) | {"transcriptPath": str(broken)}

    assert answered(config_file, end, "reviewer") == {}
    [event] = recorded(seen)
    assert event["event"] == "agentError"
    assert "transcript cannot be read" in cast("str", event["detail"])


def test_a_call_with_an_unreadable_transcript_goes_on_and_says_so(
    hooks: Hooks, tmp_path: Path
) -> None:
    seen, broken = tmp_path / "seen", tmp_path / "log.jsonl"
    _ = broken.write_text("no json\n")
    config_file = hooks({"afterTool": recording(seen)})
    ran = post_tool("run_command", {"CommandLine": "ls"}, "a")

    _ = answered(config_file, ran | {"transcriptPath": str(broken)})

    assert [event["context"] for event in recorded(seen)] == [None]
    [text] = told(config_file)
    assert text.startswith("Your context size is unknown")


def test_a_stop_lists_every_other_child_and_the_usage(
    hooks: Hooks, tmp_path: Path
) -> None:
    seen, log = tmp_path / "seen", tmp_path / "log.jsonl"
    _ = log.write_bytes(transcript_log(answer_row(text="READY x")))
    config_file = hooks({"agentStop": recording(seen)})
    for each in (CHILD_ID, SIBLING_ID):
        _ = answered(config_file, session_start(each), "reviewer")

    _ = answered(config_file, stop(CHILD_ID) | {"transcriptPath": str(log)}, "reviewer")

    [event] = recorded(seen)
    assert event["running"] == [SIBLING_ID]
    assert event["final_message"] == "READY x"
    assert len(cast("list[Json]", event["requests"])) == 1


def test_a_first_request_of_a_new_run_starts_the_child_again(hooks: Hooks) -> None:
    config_file = hooks({"agentStart": [declared("begin", None, TELL_EVENT)]})

    again = answered(config_file, invocation(CHILD_ID, 0, 9), "reviewer")

    assert again == {
        "injectSteps": [{"systemMessage": {"systemMessage": "agentStart"}}]
    }
