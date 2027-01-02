"""The built translator with small hooks of our own: what reaches them, what
agy is answered and what waits for the next model request."""

import json
import os
import select
import subprocess
import sys
from collections.abc import Callable
from pathlib import Path
from tempfile import TemporaryDirectory
from typing import cast

import pytest
from agent_hook import Json, JsonObject
from agy_payloads import (
    CHILD_ID,
    CWD,
    LAUNCH,
    LEAD_ID,
    SHELL,
    SIBLING_ID,
    TOOL_TABLE,
    answer_row,
    answered,
    config,
    invocation,
    limit,
    post_tool,
    pre_tool,
    profile_config,
    prompt_submit,
    run_hook,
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

DENY_WITH_EVENT = "import json, sys; e = json.load(sys.stdin); del e['harness']; print(json.dumps({'decision': 'deny', 'reason': json.dumps(e)}))"
DENY = 'print(\'{"decision": "deny", "reason": "no"}\')'
TELL_EVENT = "import json, sys; e = json.load(sys.stdin); print(json.dumps({'context': e['event']}))"
NEXT_LAUNCH = "00000000-0000-4000-8000-0000000000f2"

type Hooks = Callable[[JsonObject], Path]


@pytest.fixture(autouse=True)
def own_state_home(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path / "state-home"))


@pytest.fixture
def hooks(tmp_path: Path) -> Hooks:
    return lambda manifest: config(tmp_path, manifest)


def recording(file: Path) -> list[Json]:
    entry = declared("record", None, RECORD)
    command = [*cast("list[Json]", entry["command"]), str(file)]
    told_file: JsonObject = {"command": command}
    return [entry | told_file]


def recorded(file: Path) -> list[JsonObject]:
    return [json.loads(line) for line in file.read_text().splitlines()]


def test_the_tests_tool_names_are_the_built_ones() -> None:
    built = Path(cast("str", profile_config()["toolsFile"])).read_text()

    assert json.loads(built) == TOOL_TABLE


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

        done = run_hook(
            config(folder, {"beforeTool": [deny]}), "PreToolUse", json.dumps(SHELL)
        )

    answer = cast("dict[str, str]", json.loads(done.stdout))
    assert (done.returncode, answer["decision"]) == (0, "deny")
    given_back = answer["reason"]
    assert (reason * times).startswith(given_back)
    most = limit("stepBytes")
    whole = len((reason * times).encode()) <= most
    # A cut leaves out less than one more character, of 4 bytes at most.
    assert (
        given_back == reason * times if whole else len(given_back.encode()) > most - 4
    )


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

        done = run_hook(config(folder, {}), "PreToolUse", broken)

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


@pytest.mark.parametrize(
    ("own", "start"), [(LEAD_ID, "sessionStart"), (CHILD_ID, "agentStart")]
)
def test_a_start_that_was_never_told_is_told_at_the_next_request(
    hooks: Hooks, own: str, start: str
) -> None:
    tell = declared("start", None, TELL_EVENT)
    config_file = hooks({"sessionStart": [tell], "agentStart": [tell]})

    assert told(config_file, own) == [start]
    assert told(config_file, own) == []


def test_a_child_whose_start_was_never_told_is_a_known_child(
    hooks: Hooks, tmp_path: Path
) -> None:
    seen, log = tmp_path / "seen", tmp_path / "log.jsonl"
    _ = log.write_bytes(transcript_log(answer_row()))
    config_file = hooks({"agentStop": recording(seen)})
    _ = told(config_file, CHILD_ID)

    _ = answered(config_file, stop() | {"transcriptPath": str(log)})

    assert [event["running"] for event in recorded(seen)] == [[CHILD_ID]]


def test_a_note_stays_until_its_answer_got_out(hooks: Hooks) -> None:
    config_file = hooks({"promptExpansion": [declared("begin", None, TELL_EVENT)]})
    typed(config_file, "/engineer x")
    request = json.dumps(invocation(number=1, steps=1))

    lost = run_translator(config_file, "PreInvocation", request)

    assert "promptExpansion" in lost.stdout
    assert told(config_file) == ["promptExpansion"]
    assert told(config_file) == []


@pytest.mark.parametrize("first_is_lost", [False, True])
def test_notes_over_one_answer_arrive_whole_over_the_next_ones(
    hooks: Hooks, *, first_is_lost: bool
) -> None:
    size = limit("answerBytes")
    code = f"import json, sys; e = json.load(sys.stdin); print(json.dumps({{'context': e['args'] + 'x' * {size}}}))"
    config_file = hooks({"promptExpansion": [declared("long", None, code)]})
    for name in ("first", "second"):
        typed(config_file, f"/engineer {name}")
    if first_is_lost:
        request = json.dumps(invocation(number=1, steps=1))
        assert run_translator(config_file, "PreInvocation", request).returncode == 0

    answers = ["".join(told(config_file)) for _ in range(4)]

    assert "".join(answers) == f"first{'x' * size}second{'x' * size}"
    assert [bool(text) for text in answers] == [True, True, True, False]


def typed(config_file: Path, prompt: str) -> None:
    done = run_hook(config_file, "UserPromptSubmit", json.dumps(prompt_submit(prompt)))
    assert (done.returncode, done.stderr) == (0, ""), done.stderr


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


@pytest.mark.parametrize("starter", [None, b"", b"\xff"])
def test_while_its_parent_is_unknown_a_child_messages_nobody(
    hooks: Hooks, tmp_path: Path, starter: bytes | None
) -> None:
    """Its parent, `SIBLING_ID`, is itself a child of the lead."""
    config_file = hooks({})
    spawn = post_tool(
        "invoke_subagent", {"TypeName": "reviewer"}, spawn_result(SIBLING_ID)
    )
    _ = answered(config_file, spawn)
    children = tmp_path / "state-home" / "kategory-antigravity" / "children"
    if starter is not None:
        _ = (children / LEAD_ID / CHILD_ID).write_bytes(starter)

    for to in (SIBLING_ID, LEAD_ID):
        refused = answered(config_file, message(to), "reviewer")
        assert refused["decision"] == "deny"
        assert "not known yet" in cast("str", refused["reason"])


def test_a_child_messages_a_finished_child(hooks: Hooks, tmp_path: Path) -> None:
    log = tmp_path / "log.jsonl"
    _ = log.write_bytes(transcript_log(answer_row(text="READY x")))
    config_file = hooks({})
    for each in (CHILD_ID, SIBLING_ID):
        _ = answered(config_file, session_start(each), "reviewer")
    spawn = post_tool("invoke_subagent", {"TypeName": "reviewer"}, spawn_result())
    _ = answered(config_file, spawn)

    end = stop(SIBLING_ID) | {"transcriptPath": str(log)}
    assert answered(config_file, end, "reviewer") == {}

    assert answered(config_file, message(SIBLING_ID), "reviewer") == {
        "decision": "allow"
    }


# ---- Kills -------------------------------------------------------------------


@pytest.mark.parametrize(
    ("error", "killed"), [("", [CHILD_ID, SIBLING_ID]), ("failed", [])]
)
def test_a_kill_of_all_that_worked_stops_each_child(
    hooks: Hooks, tmp_path: Path, error: str, killed: list[str]
) -> None:
    seen = tmp_path / "seen"
    for each in (CHILD_ID, SIBLING_ID):
        spawn = post_tool(
            "invoke_subagent", {"TypeName": "reviewer"}, spawn_result(each)
        )
        _ = answered(hooks({}), spawn)
    kill = post_tool("manage_subagents", {"Action": "kill_all"}, "", error)

    _ = answered(hooks({"afterTool": recording(seen)}), kill)

    inputs = [cast("JsonObject", event["input"]) for event in recorded(seen)]
    stopped = [each["task_id"] for each in inputs if "task_id" in each]
    assert sorted(cast("list[str]", stopped)) == sorted(killed)


# ---- The project's rules -----------------------------------------------------


def python_rule(project: Path, files: str = "**/*.py") -> Path:
    rule = project / ".claude" / "rules" / "py.md"
    rule.parent.mkdir(parents=True)
    _ = rule.write_text(f"---\npaths:\n  - '{files}'\n---\nTYPES")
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
    config_file = config(tmp_path, {}, project_rules=rules)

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
    config_file = config(tmp_path, {})
    # A file where the markers' folder goes.
    markers = tmp_path / "state-home" / "kategory-antigravity" / "rules"
    markers.parent.mkdir(parents=True)
    _ = markers.write_text("")

    done = run_translator(config_file, "PostToolUse", json.dumps(read_in(project)))

    assert done.returncode == 1
    assert ["TYPES" in text for text in told(config_file)] == [True]


@pytest.mark.parametrize(("over", "named"), [(0, False), (1, True)])
def test_a_project_file_agy_cuts_is_named_at_the_start(
    hooks: Hooks, tmp_path: Path, over: int, *, named: bool
) -> None:
    long = tmp_path / "CLAUDE.md"
    _ = long.write_bytes(b"a" * (limit("ruleFileBytes") + over))
    config_file = hooks({})

    _ = answered(config_file, session_start() | {"cwd": str(tmp_path)})

    assert [str(long) in text for text in told(config_file)] == [True] * named


@pytest.mark.parametrize("path", ["{project}/sub/a.py", "a.py"])
def test_in_a_subfolder_the_rules_of_the_repository_are_given(
    tmp_path: Path, path: str
) -> None:
    project = tmp_path / "project"
    _ = python_rule(project, "sub/*.py")
    subfolder = in_a_repository(project)
    config_file = config(tmp_path, {})
    args: JsonObject = {"Path": path.format(project=project)}

    read = post_tool("read_file", args, "x") | {"cwd": str(subfolder)}
    _ = answered(config_file, read)

    assert ["TYPES" in text for text in told(config_file)] == [True]


def test_in_a_subfolder_the_cut_file_named_is_the_one_of_the_repository(
    hooks: Hooks, tmp_path: Path
) -> None:
    project = tmp_path / "project"
    subfolder = in_a_repository(project)
    for folder in (tmp_path, project, subfolder):
        _ = (folder / "CLAUDE.md").write_bytes(b"a" * (limit("ruleFileBytes") + 1))
    config_file = hooks({})

    _ = answered(config_file, session_start() | {"cwd": str(subfolder)})

    [text] = told(config_file)
    assert text.startswith(f"{project / 'CLAUDE.md'} is longer")
    assert text.count("is longer") == 1


@pytest.mark.parametrize("empty", [".git", ".jj"])
def test_the_repository_is_the_one_agy_finds(
    hooks: Hooks, tmp_path: Path, empty: str
) -> None:
    """A Jujutsu repository counts and an empty `.git` does not."""
    project = tmp_path / "project"
    subfolder = in_a_repository(project)
    folder = subfolder / "deeper"
    folder.mkdir()
    (subfolder / empty).mkdir()
    for each in (project, subfolder):
        _ = (each / "CLAUDE.md").write_bytes(b"a" * (limit("ruleFileBytes") + 1))
    config_file = hooks({})

    _ = answered(config_file, session_start() | {"cwd": str(folder)})

    root = {".git": project, ".jj": subfolder}[empty]
    [text] = told(config_file)
    assert text.startswith(f"{root / 'CLAUDE.md'} is longer")


def in_a_repository(project: Path) -> Path:
    """A subfolder of `project`, a linked worktree: its `.git` is a file."""
    subfolder = project / "sub"
    subfolder.mkdir(parents=True)
    _ = (project / ".git").write_text("gitdir: elsewhere\n")
    return subfolder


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


@pytest.mark.parametrize("text", ["READY of its last run", None])
def test_a_run_that_was_cut_short_stops_and_reports_nothing(
    hooks: Hooks, tmp_path: Path, text: str | None
) -> None:
    seen, log = tmp_path / "seen", tmp_path / "log.jsonl"
    _ = log.write_bytes(transcript_log(answer_row(text=text)))
    config_file = hooks({"beforeTool": recording(seen), "agentStop": recording(seen)})

    end = stop(CHILD_ID, "USER_CANCELED") | {"transcriptPath": str(log)}

    assert answered(config_file, end, "reviewer") == {}
    [event] = recorded(seen)
    assert (event["event"], event["final_message"]) == ("agentStop", None)
    assert len(cast("list[Json]", event["requests"])) == 1


@pytest.mark.parametrize("running", ["auto", ""])
def test_a_hand_back_and_a_stop_name_the_model_that_answered(
    hooks: Hooks, tmp_path: Path, running: str
) -> None:
    seen, log = tmp_path / "seen", tmp_path / "log.jsonl"
    _ = log.write_bytes(transcript_log(answer_row()))
    config_file = hooks({"beforeTool": recording(seen), "agentStop": recording(seen)})

    end = stop(CHILD_ID) | {"transcriptPath": str(log), "modelName": running}
    _ = answered(config_file, end, "reviewer")

    assert [(event["event"], event["response_model"]) for event in recorded(seen)] == [
        ("beforeTool", "gemini-4-neon"),
        ("agentStop", "gemini-4-neon"),
    ]


@pytest.mark.parametrize("continuing", [False, True])
def test_a_refused_hand_back_continues_once(
    hooks: Hooks, tmp_path: Path, *, continuing: bool
) -> None:
    log = tmp_path / "log.jsonl"
    _ = log.write_bytes(transcript_log(answer_row(text="no token")))
    config_file = hooks({"beforeTool": [declared("no", None, DENY)]})

    end = stop(CHILD_ID, continuing=continuing) | {"transcriptPath": str(log)}
    told_to = answered(config_file, end, "reviewer")

    assert told_to == ({} if continuing else {"decision": "continue", "reason": "no"})


# ---- The wake ----------------------------------------------------------------


def turn_over(folder: Path, end: JsonObject, text: str = "done") -> JsonObject:
    """`end` in `folder`, after an answer of `text`."""
    log = folder / "log.jsonl"
    _ = log.write_bytes(transcript_log(answer_row(text=text)))
    return end | {"cwd": str(folder), "transcriptPath": str(log)}


def test_a_leads_stop_starts_its_wake_detached_in_its_folder(tmp_path: Path) -> None:
    started, wake = tmp_path / "started", tmp_path / "wake"
    os.mkfifo(started)
    _ = wake.write_text(f"""#!{sys.executable}
import json, os, sys
leads_session = os.getsid(0) == os.getpid()
facts = [sys.argv[1:], os.getcwd(), sys.stdin.read(), leads_session]
open({str(started)!r}, "w").write(json.dumps(facts))
""")
    wake.chmod(0o755)
    config_file = config(tmp_path, {}, wake=wake)

    _ = answered(config_file, turn_over(tmp_path, stop()))

    # For writing too, so the open waits for nobody.
    pipe = os.open(started, os.O_RDWR)
    assert select.select([pipe], [], [], 30)[0], "no wake was started"
    facts = cast("list[Json]", json.loads(os.read(pipe, 4096)))
    os.close(pipe)
    assert facts == [[LAUNCH, LEAD_ID], str(tmp_path.resolve()), "", True]


@pytest.mark.parametrize(
    ("end", "text", "starts"),
    [
        (stop(), "done", True),
        (stop(idle=False), "done", True),
        (stop(reason="USER_CANCELED"), "done", True),
        (stop(reason="ERROR", error="quota"), "done", True),
        # A blank answer: the lead is told to go on.
        (stop(), "", False),
        (stop(continuing=True), "", True),
        (stop(CHILD_ID), "done", False),
    ],
)
def test_only_a_lead_whose_turn_is_over_gets_a_wake(
    tmp_path: Path, end: JsonObject, text: str, *, starts: bool
) -> None:
    # One that cannot start: the hook says so at once, so there is no wait for a
    # wake that must not come.
    config_file = config(tmp_path, {}, wake=tmp_path / "missing")

    done = run_hook(config_file, "Stop", json.dumps(turn_over(tmp_path, end, text)))

    assert ("FileNotFoundError" in done.stderr) == starts, done.stderr


def test_a_stop_in_a_folder_that_is_gone_is_answered_and_starts_no_wake(
    tmp_path: Path,
) -> None:
    config_file = config(tmp_path, {}, wake=tmp_path / "missing")

    end = turn_over(tmp_path, stop()) | {"cwd": str(tmp_path / "gone")}

    assert answered(config_file, end) == {}


@pytest.mark.parametrize("start_was_told", [True, False])
def test_a_first_request_of_a_new_run_starts_the_child_once(
    hooks: Hooks, *, start_was_told: bool
) -> None:
    config_file = hooks({"agentStart": [declared("begin", None, TELL_EVENT)]})
    if start_was_told:
        _ = answered(config_file, session_start(CHILD_ID), "reviewer")
        assert told(config_file, CHILD_ID) == ["agentStart"]

    again = answered(config_file, invocation(CHILD_ID, 0, 9), "reviewer")

    assert again == {
        "injectSteps": [{"systemMessage": {"systemMessage": "agentStart"}}]
    }
