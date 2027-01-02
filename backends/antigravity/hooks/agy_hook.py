"""What agy 1.6.5 runs for each of its hook events, through hook-wrapper.sh:

    agy_hook.py <config.json> <role> <event> <sent>     the payload on stdin

It makes agy's event the neutral one, runs the profile's hooks on it with
`agent_hook`'s dispatcher and prints agy's answer. agy_protocol.py decides,
agy_transcript.py reads the model's answers, agy_store.py keeps what must last
from one call to the next. This file only joins them.

Any exception exits 1 with its traceback on stderr. None is caught to go on:
the wrapper makes a PreToolUse with no answer a deny.

Only a PreInvocation can hand text to the agent. So what the hooks say at any
other event waits as a note for the next one. Its answer may still be lost, so
it removes no note: it writes the files of those it sent to <sent>, each ended by
a NUL, and the wrapper removes them once the answer is out.

A lead's Stop also starts ../relay/wake.sh, which outlives it.

config.json: {toolsFile, manifest, skillsDir, projectRules, stepBytes,
ruleFileBytes, answerBytes, readLines, wake}, the sizes from ../budget. The env:
KATEGORY_LAUNCH_ID, a UUID for each launch of agy, and XDG_STATE_HOME or HOME.
"""

import os
import subprocess
import sys
import time
from collections.abc import Sequence
from dataclasses import dataclass, replace
from pathlib import Path
from uuid import NAMESPACE_URL, uuid4, uuid5

from agent_hook import (
    AfterTool,
    Allow,
    BeforeTool,
    Denial,
    Deny,
    HookName,
    Manifest,
    Note,
    Observed,
    Role,
    Tool,
    Verdict,
    dispatch_note,
    dispatch_verdict,
    guard_denials,
    hooks_for,
    parse_json,
    parse_manifest,
    record_denials,
    run_note_hook,
    run_verdict_hook,
)
from agy_project import project_root
from agy_protocol import (
    Answered,
    Called,
    Calling,
    Continue,
    Conversation,
    ConversationId,
    CutShort,
    Ended,
    Failed,
    HandBack,
    Invoking,
    ModelFailed,
    Prompted,
    Returned,
    SessionStarted,
    StillRunning,
    Stopped,
    ToolNames,
    after_tool,
    agent_error,
    agent_stop,
    before_tool,
    conversation_id,
    encoded,
    expansion,
    flush,
    handback,
    kill_target,
    parse_payload,
    parse_tools,
    rerun,
    resumed,
    retry,
    started,
    stop_answer,
    stop_decision,
    verdict_answer,
)
from agy_store import (
    LaunchId,
    StartedBy,
    StarterUnknown,
    Store,
    mark_rule,
    open_store,
    parse_launch,
    read_launch,
    read_notes,
    register_child,
    rule_given,
    split_sent,
    starter,
    stopping,
    victims,
    write_launch,
    write_note,
)
from agy_transcript import (
    Answer,
    context_size,
    last_text,
    read_answers,
    requests,
    response_model,
)
from rule_match import Rule, load_rules

PARENT_REASON = (
    "Blocked: a subagent does not message its parent. Put the report in your"
    " last message as plain text: your parent gets it when you end."
)
UNKNOWN_PARENT_REASON = (
    "Blocked: your parent is not known yet, and a subagent does not message its"
    " parent. Put a report in your last message as plain text: your parent gets it"
    " when you end. A message to another agent can be tried again."
)


@dataclass(frozen=True, slots=True)
class Config:
    tools: ToolNames
    manifest: Manifest
    skills_dir: Path
    project_rules: bool
    step_bytes: int
    rule_file_bytes: int
    answer_bytes: int
    read_lines: int
    wake: Path


@dataclass(frozen=True, slots=True)
class Unreadable:
    """The transcript is there, but its answers are not known."""

    reason: str


def main() -> None:
    config_file, role_name, event, sent_file = sys.argv[1:]
    config = parse_config(Path(config_file).read_text())
    role = Role(role_name)
    # Bytes, so that no locale decides how it is read.
    payload = parse_payload(sys.stdin.buffer.read().decode())
    store = open_store(os.environ)
    match event, payload:
        case "SessionStart", SessionStarted():
            session_started(config, store, role, payload, own_launch())
        case "UserPromptSubmit", Prompted():
            prompted(config.manifest, config.skills_dir, store, role, payload)
        case "PreInvocation", Invoking():
            invoking(config, store, role, payload, own_launch(), Path(sent_file))
        case "PreToolUse", Calling():
            calling(config, store, role, payload)
        case "PostToolUse", Called():
            called(config, store, role, payload)
        case "Stop", Stopped():
            stopped(
                config.manifest,
                config.step_bytes,
                config.wake,
                store,
                role,
                payload,
                own_launch(),
            )
        case _:
            raise ValueError(f"the payload is not of the event {event}")


def parse_config(text: str) -> Config:
    match parse_json(text):
        case {
            "toolsFile": str(tools_file),
            "manifest": str(manifest),
            "skillsDir": str(skills_dir),
            "projectRules": bool(project_rules),
            "stepBytes": int(step_bytes),
            "ruleFileBytes": int(rule_file_bytes),
            "answerBytes": int(answer_bytes),
            "readLines": int(read_lines),
            "wake": str(wake),
        }:
            return Config(
                parse_tools(Path(tools_file).read_text()),
                parse_manifest(Path(manifest).read_text()),
                Path(skills_dir),
                project_rules,
                step_bytes,
                rule_file_bytes,
                answer_bytes,
                read_lines,
                Path(wake),
            )
        case _:
            raise ValueError("config.json lacks a field")


def own_launch() -> LaunchId:
    return parse_launch(os.environ["KATEGORY_LAUNCH_ID"])


# ---- Events ------------------------------------------------------------------


def session_started(
    config: Config, store: Store, role: Role, payload: SessionStarted, launch: LaunchId
) -> None:
    tell_start(config.manifest, rule_limit(config), store, role, payload)
    write_launch(store, payload.conversation.own, launch)
    answer("{}")


def prompted(
    manifest: Manifest, skills_dir: Path, store: Store, role: Role, payload: Prompted
) -> None:
    """Prints nothing, the portable event's way to have no opinion."""
    skills = {folder.name for folder in skills_dir.iterdir()}
    match expansion(role, payload, skills):
        case None:
            pass
        case event:
            tell(store, payload.session, observe(manifest, event))


def invoking(  # noqa: PLR0913 - what main read, and nothing else
    config: Config,
    store: Store,
    role: Role,
    payload: Invoking,
    launch: LaunchId,
    sent_file: Path,
) -> None:
    conversation = payload.conversation
    own = conversation.own
    match read_launch(store, own):
        case None:
            # Its SessionStart failed or never came.
            start = SessionStarted(conversation)
            tell_start(config.manifest, rule_limit(config), store, role, start)
        case before if conversation.is_root and before != launch:
            event = resumed(role, payload)
            tell(store, own, observe(config.manifest, event))
        case str():
            match rerun(role, payload, spawn_prompt(conversation.transcript)):
                case None:
                    pass
                case again:
                    tell(store, own, observe(config.manifest, again))
    # After the start was told: a hook that dies before it tells it again.
    write_launch(store, own, launch)
    notes = read_notes(store, own)
    flushed = flush(
        [note.text for note in notes], config.step_bytes, config.answer_bytes
    )
    sent = split_sent(store, notes, flushed.left)
    _ = sent_file.write_bytes(b"".join(os.fsencode(file) + b"\0" for file in sent))
    answer(encoded(flushed.answer))


def calling(config: Config, store: Store, role: Role, payload: Calling) -> None:
    event = before_tool(
        role, payload, config.tools, config.skills_dir, config.read_lines
    )
    verdict, denials = parent_message(store, payload.conversation, event) or (
        dispatch_verdict(hooks_for(config.manifest, event), event, run_verdict_hook)
    )
    match verdict:
        case Deny():
            # Its answer holds the context too.
            pass
        case Allow() as allow:
            tell(store, payload.conversation.own, Note(allow.context))
    answer(encoded(verdict_answer(verdict, config.step_bytes)))
    record_denials(
        config.manifest, lambda: guard_denials(event, payload.call.name, denials)
    )


def called(config: Config, store: Store, role: Role, payload: Called) -> None:
    conversation = payload.conversation
    own, root = conversation.own, conversation.root
    match read_transcript(conversation):
        case Unreadable(reason):
            tell(store, own, Note(f"Your context size is unknown: {reason}"))
            size = None
        case tuple() as answers:
            size = context_size(answers)
    target = kill_target(payload, config.tools)
    events = after_tool(
        role,
        payload,
        config.tools,
        config.skills_dir,
        config.read_lines,
        size,
        () if target is None else victims(store, root, own, target),
    )
    for event in events:
        # Before its hooks run: an agentStop meanwhile must list the child.
        match started_child(event):
            case None:
                pass
            case child:
                register_child(store, root, child, StartedBy(own))
        tell(store, own, observe(config.manifest, event))
        if config.project_rules and isinstance(payload.outcome, Returned):
            project = project_root(conversation.cwd)
            give_rules(store, own, project, touched_file(event))
    answer("{}")


def stopped(  # noqa: PLR0913 - what main read, and nothing else
    manifest: Manifest,
    step_bytes: int,
    wake: Path,
    store: Store,
    role: Role,
    payload: Stopped,
    launch: LaunchId,
) -> None:
    match read_transcript(payload.conversation):
        case Unreadable(reason):
            # No report is known, so it ends as an error: in silence its step
            # would stay open for good.
            answers, ended = (), failed(payload, reason)
        case tuple() as answers:
            ended = payload
    decision = stop_decision(ended, last_text(answers))
    match decision:
        case StillRunning() | Continue():
            pass
        case Failed(detail):
            _ = observe(manifest, agent_error(role, payload, detail))
        case Ended(final_message):
            stop_agent(manifest, store, role, payload, answers, final_message)
        case HandBack(report):
            model = response_model(answers, payload.conversation.model)
            event = handback(role, payload, report, model)
            # An allow's context is for an agent that has already stopped.
            verdict, _ = dispatch_verdict(
                hooks_for(manifest, event), event, run_verdict_hook
            )
            match retry(verdict, continuing=payload.continuing):
                case None:
                    stop_agent(manifest, store, role, payload, answers, report or None)
                case again:
                    decision = again
    answer(encoded(stop_answer(decision, step_bytes)))
    match decision:
        case Continue():
            pass
        case StillRunning() | Ended() | Failed() | HandBack():
            start_wake(wake, payload.conversation, launch)


# ---- What an event needs -----------------------------------------------------


def rule_limit(config: Config) -> int | None:
    """None where agents get no rules of the project."""
    return config.rule_file_bytes if config.project_rules else None


def tell_start(
    manifest: Manifest,
    rule_file_bytes: int | None,
    store: Store,
    role: Role,
    payload: SessionStarted,
) -> None:
    conversation = payload.conversation
    own = conversation.own
    if not conversation.is_root:
        register_child(store, conversation.root, own, StarterUnknown())
    event = started(role, payload, spawn_prompt(conversation.transcript))
    tell(store, own, observe(manifest, event))
    if rule_file_bytes is not None:
        tell(store, own, long_files(project_root(conversation.cwd), rule_file_bytes))


def stop_agent(  # noqa: PLR0913 - what stopped knows, and nothing else
    manifest: Manifest,
    store: Store,
    role: Role,
    payload: Stopped,
    answers: Sequence[Answer],
    final_message: str | None,
) -> None:
    conversation = payload.conversation
    with stopping(store, conversation.root, conversation.own) as running:
        event = agent_stop(
            role,
            payload,
            running,
            final_message,
            response_model(answers, conversation.model),
            requests(answers),
        )
        # Nobody is left to read its note.
        _ = observe(manifest, event)


def start_wake(wake: Path, conversation: Conversation, launch: LaunchId) -> None:
    """In a session of its own and with none of our streams, so agy neither waits
    for it nor ends it. A folder that is gone holds no run to wake for."""
    if conversation.is_root and conversation.cwd.is_dir():
        _ = subprocess.Popen(
            [wake, launch, conversation.own],
            cwd=conversation.cwd,
            stdin=subprocess.DEVNULL,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            start_new_session=True,
        )


def started_child(event: AfterTool) -> ConversationId | None:
    match event.tool, event.output:
        case Tool.DELEGATE, {"agentId": str(child)}:
            return conversation_id(child)
        case Tool.DELEGATE, _:
            # A spawn that failed.
            return None
        case (
            (
                Tool.SHELL
                | Tool.READ
                | Tool.EDIT
                | Tool.WRITE
                | Tool.HANDBACK
                | Tool.WEB
                | Tool.SKILL
                | Tool.STOP_AGENT
                | Tool.CONTINUE_AGENT
                | Tool.OTHER
            ),
            _,
        ):
            return None


def failed(payload: Stopped, reason: str) -> Stopped:
    """The model's own error says more than a transcript nobody can read."""
    match payload.ending:
        case ModelFailed():
            return payload
        case Answered() | CutShort():
            return replace(payload, ending=ModelFailed(reason))


def parent_message(
    store: Store, conversation: Conversation, event: BeforeTool
) -> tuple[Verdict, tuple[Denial, ...]] | None:
    """The deny of a child's message to its parent, as `dispatch_verdict` gives
    one. While the parent is unknown, any target may be it, another child too."""
    if event.tool is not Tool.CONTINUE_AGENT or conversation.is_root:
        return None
    to = event.input.get("to")
    match starter(store, conversation.root, conversation.own):
        case StartedBy(parent):
            if to != parent:
                return None
            reason = PARENT_REASON
        case StarterUnknown():
            reason = UNKNOWN_PARENT_REASON
    return Deny(reason), (Denial(HookName("antigravity-parent"), reason),)


def observe(manifest: Manifest, event: Observed) -> Note:
    return dispatch_note(hooks_for(manifest, event), event, run_note_hook)


def tell(store: Store, conversation: ConversationId, note: Note) -> None:
    match note.context:
        case None:
            pass
        case context:
            write_note(store, conversation, context, time.time_ns(), uuid4())


def read_transcript(conversation: Conversation) -> tuple[Answer, ...] | Unreadable:
    try:
        return read_answers(conversation.own, conversation.transcript)
    except (ValueError, OSError) as error:
        return Unreadable(f"the transcript cannot be read: {error}")


def spawn_prompt(transcript: Path | None) -> str | None:
    """What a child was started with, from the message agy leaves it beside its
    transcript's folder. That format is undocumented, so any other is None: the
    kernel then links the child when its starter's call returns."""
    if transcript is None:
        return None
    for file in sorted((transcript.parent.parent / "messages").glob("*.json")):
        try:
            message = parse_json(file.read_text())
        except (ValueError, OSError):
            continue
        match message:
            case {
                "content": str(prompt),
                "sourceMetadata": {"tool": {"toolCall": {"name": "invoke_subagent"}}},
            }:
                return prompt
            case _:
                pass
    return None


# ---- The project's rules -----------------------------------------------------


def long_files(project: Path, limit: int) -> Note:
    """agy cuts a role's `rules:` file over `limit` bytes. Frontmatter counts
    here and not for agy: at worst a whole file is named too."""
    cut = [
        (
            f"{file} is longer than what you were given of it. Read the rest of it"
            f" with read_file before you work: only its first {limit} bytes are here."
        )
        for file in (project / "CLAUDE.md", project / "AGENTS.md")
        if file.is_file() and file.stat().st_size > limit
    ]
    return Note("\n".join(cut) or None)


def touched_file(event: AfterTool) -> str | None:
    match event.tool, event.input.get("file_path"):
        case Tool.READ | Tool.EDIT | Tool.WRITE, str(file):
            # A relative path is one from the cwd, not from the project's root.
            return str(event.cwd / file)
        case Tool.READ | Tool.EDIT | Tool.WRITE, _:
            # The agent's own arguments: it may leave the path out.
            return None
        case (
            (
                Tool.SHELL
                | Tool.HANDBACK
                | Tool.WEB
                | Tool.DELEGATE
                | Tool.SKILL
                | Tool.STOP_AGENT
                | Tool.CONTINUE_AGENT
                | Tool.OTHER
            ),
            _,
        ):
            return None


def give_rules(
    store: Store, conversation: ConversationId, project: Path, file: str | None
) -> None:
    """Each rule once. Its note comes before its marker, under a name fixed by
    the rule: a crash between the two gives it twice, never not at all, and two
    reads at once write one note."""
    loaded = load_rules(project, file)
    for rule in loaded.rules:
        if not rule_given(store, conversation, rule.path):
            note = uuid5(NAMESPACE_URL, rule.path.as_uri())
            write_note(store, conversation, instructions(rule), 0, note)
            mark_rule(store, conversation, rule.path)
    failures = [
        f"Rule {failure.path} could not be read: {failure.error}"
        for failure in loaded.failures
    ]
    tell(store, conversation, Note("\n".join(failures) or None))


def instructions(rule: Rule) -> str:
    """As backends/opencode/hooks/opencode_adapter.py words it."""
    return (
        f"<system-reminder>\nInstructions from: {rule.path}\n{rule.text}\n"
        "</system-reminder>"
    )


def answer(text: str) -> None:
    print(text, flush=True)


if __name__ == "__main__":
    main()
