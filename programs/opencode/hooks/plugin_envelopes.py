"""The envelopes plugin/kategory.js sends agent-hook-opencode, built as the
plugin builds them: every test of the adapter draws on these. They carry
OpenCode 2.5.1's own V2 plugin hook input and output (core/src/tool/*.ts,
session.context()'s assistant messages, session.synthetic's metadata)."""

import json
import os
import subprocess
from collections.abc import Sequence
from pathlib import Path
from typing import cast

from agent_hook import Json, JsonObject

LEAD = "ses_lead"
CHILD = "ses_child"
CWD = Path("/work/repo")
CALL = "call_1"


def envelope(hook: str, directory: Path = CWD, **fields: Json) -> JsonObject:
    """The lead's envelope: its session is its own root."""
    common: JsonObject = {
        "hook": hook,
        "sessionID": LEAD,
        "rootID": LEAD,
        "agent": "build",
        "directory": str(directory),
    }
    return common | fields


def in_child(payload: JsonObject, agent: Json = "implementer") -> JsonObject:
    return payload | {"sessionID": CHILD, "agent": agent}


def before(  # noqa: PLR0913 - one parameter per envelope field
    tool: str,
    args: JsonObject,
    history: Sequence[str] = (),
    directory: Path = CWD,
    call: str = CALL,
    model: Json = None,
    agent_models: JsonObject | None = None,
) -> JsonObject:
    return envelope(
        "before",
        directory,
        tool=tool,
        args=args,
        callID=call,
        history=[*history],
        model=model,
        agentModels={} if agent_models is None else agent_models,
    )


def model_of(provider: str, model: str) -> JsonObject:
    """A ModelRef, as a message, an agent's config or a step names it."""
    return {"providerID": provider, "id": model}


def after(  # noqa: PLR0913 - one parameter per envelope field
    tool: str,
    args: JsonObject,
    output: str,
    messages: Sequence[Json] = (),
    directory: Path = CWD,
    call: str = CALL,
    metadata: JsonObject | None = None,
) -> JsonObject:
    """A completed call: its result's content is `output` as one text part."""
    result: JsonObject = {
        "content": [{"type": "text", "text": output}],
        "metadata": {} if metadata is None else metadata,
    }
    return envelope(
        "after",
        directory,
        tool=tool,
        args=args,
        callID=call,
        status="completed",
        result=result,
        messages=[*messages],
    )


def spawned(
    args: JsonObject, child: str = CHILD, call: str = CALL, directory: Path = CWD
) -> JsonObject:
    """The subagent tool's after: it started `child` in the background."""
    metadata: JsonObject = {"sessionID": child, "status": "running"}
    return after(
        "subagent", args, "started", directory=directory, call=call, metadata=metadata
    )


def call_tokens(
    sent: int, read: int = 0, write: int = 0, output: int = 0, reasoning: int = 0
) -> JsonObject:
    """A model call's `tokens`, as an assistant message tells them."""
    return {
        "input": sent,
        "output": output,
        "reasoning": reasoning,
        "cache": {"read": read, "write": write},
    }


def assistant(
    message_id: str,
    tokens: Json = None,
    completed: int | None = 1_765_000_000_000,
    model: JsonObject | None = None,
    text: str | None = None,
) -> JsonObject:
    """An assistant message of ctx.session.context(), with the model that
    answered it: `tokens` None while it is in flight, `completed` in epoch ms."""
    time: JsonObject = {"created": 1_764_999_999_000}
    content: list[Json] = [] if text is None else [{"type": "text", "text": text}]
    message: JsonObject = {
        "id": message_id,
        "time": time if completed is None else time | {"completed": completed},
        "model": model_of("anthropic", "claude-opus-5-5") if model is None else model,
        "content": content,
    }
    return message | ({} if tokens is None else {"tokens": tokens})


def ended(  # noqa: PLR0913 - one parameter per envelope field
    state: str,
    messages: Sequence[Json] = (),
    running: Sequence[str] = (),
    child: str = CHILD,
    agent: Json = "implementer",
    directory: Path = CWD,
) -> JsonObject:
    """A child's end, as session.synthetic tells its parent, the lead."""
    metadata: JsonObject = {
        "source": "subagent",
        "childID": child,
        "agent": agent,
        "state": state,
    }
    return envelope(
        "ended",
        directory,
        metadata=metadata,
        running=[*running],
        messages=[*messages],
    )


def handed_back(
    text: str, child: str = CHILD, agent: Json = "implementer", directory: Path = CWD
) -> JsonObject:
    """A child that completed with `text` as its last reply."""
    reply = assistant(f"msg_{child}", call_tokens(10), text=text)
    return ended("completed", [reply], child=child, agent=agent, directory=directory)


def answer(payload: JsonObject, manifest: Path | None = None) -> JsonObject:
    """What the plugin reads back from the profile's hooks for `payload`:
    opencode-kategory's, unless `manifest` names others. python-tests names the
    built adapter and the profile's manifest (python.nix); they are read here,
    not at import, so a test that only builds envelopes needs neither."""
    hooks = manifest or Path(os.environ["AGENT_HOOK_OPENCODE_MANIFEST"])
    done = subprocess.run(
        [
            os.environ["AGENT_HOOK_OPENCODE"],
            os.environ["AGENT_HOOK_OPENCODE_TOOLS"],
            str(hooks),
        ],
        input=json.dumps(payload),
        capture_output=True,
        text=True,
        check=False,
    )
    assert (done.returncode, done.stderr) == (0, ""), done.stderr
    return cast("JsonObject", json.loads(done.stdout))
