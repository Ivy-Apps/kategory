---
paths:
  - "backends/claude-code/hooks/**"
  - "backends/claude-code/wake/**"
---

## Claude Code backend: hooks

`hooks/` holds Claude's side of the vendor-free hooks: the `contract` it
relies on and the `adapter` its settings point at. The hooks themselves, the
guards among them, are the frontend's (`agents-frontend.md`).
`checks.python-tests` tests both; its `adapter/test_guards.py` runs every
flavor's settings.json hook commands on Claude payloads shaped as the snapshot
recorded.

### `contract`

The hooks rely on what Claude Code sends and honours: payload keys, tool
names (`SubagentHandback` among them), `SessionStart` sources, cwd, and
`updatedInput`. The flake check `checks.probe-agents-hooks` (Linux only),
which `just probe-agents-hooks` builds, snapshots that from the real client in
the Nix sandbox, the factory's too, against `model.py`, a scripted Messages
API on 127.0.0.1. It runs in auto mode, the one mode that offers
`SubagentHandback`, with `CLAUDE_CODE_AUTO_MODE_SERVER=0` in the probe's env
alone: the mock cannot answer the server's review. Its settings are the shipped
`withHooks` (`codegen/hooks.nix`) over every vocabulary event, so all eleven
Claude events fire with the shipped matchers and timeouts. The shipped
telemetry env (`telemetry.nix`) goes to a `state listener` of the run's own on
a free port, and the record counts how each transcript `requestId` meets its
usage rows: one row each, same session and agent. The mock sends a
`request-id` header for that. `--update` copies
the check's `observed` run into `snapshot.json`, and writes both clients'
delivery records (`agents-backend.md`, Delivery). A Claude Code update must run
it (`dependency-updates.md`). A new request kind the mock does not know fails
with a 400 naming it: extend `model.py`, not the snapshot.

`just probe-agents-hooks --live` (`live.py`) runs one real haiku session with
the person's login: a typed skill, a Skill call, a denied Bash call,
subagents at depth 1 and 2, one in the background, and a background one the
lead stops with `TaskStop`. Pure `checks` over the hook
payloads and the transcripts they name assert the events, their linked ids,
and that additionalContext and the deny reason reach the model. A transcript
line counts only through its `message`: the client also logs each hook's raw
output there. `test_live.py` runs them over `fixtures/live-run.json`, one real
run. Where the person's login may not be used, as on the factory, `--live`
is left to the owner.

`capture.py` runs the shipped wrappers against the same mock and saves the
first request of every role, lead and skill, raw, as
`<flavor>/<name>.json`: `delivery.captures`. `checks.claude-delivery`
reads them (`agents-backend.md`, Delivery). Nix derives each flavor's names
from `agents.manifest`; one with no capture fails the build. A capture's
`sent`, the hook lines and brief it expects, is written by hand in
`capture.py`: change it with the kernel's text.

### `adapter`

`agent-hook-claude <tools.json> <manifest.json>` is what `codegen/hooks.nix`
registers for a profile's vendor-free hooks (`agents-frontend.md`). It turns
Claude's hook JSON into the neutral event, runs the frontend's dispatcher in
process and prints the folded result as Claude's output. A tool with no
vendor-free name reaches it as `other`, only where a hook names no tools: such
an event's entry has no matcher. It reads the calling agent's own transcript
tail for a shell call's `history` and a result's `context`; an unreadable one
gives none. Input it cannot read exits 1, which Claude shows and lets the call
go on.

| Claude event | Neutral event | Output |
|---|---|---|
| `SessionStart` | `sessionStart` | `additionalContext` |
| `PreToolUse` | `beforeTool` | `permissionDecision: deny` and its reason, or `additionalContext`; then one `toolDenied` per denying hook |
| `PostToolUse` | `afterTool` | `additionalContext` |
| `PostToolUseFailure` (the `afterTool` matcher) | none: no hook runs on a failed call | `{}` |
| `PermissionDenied` (no matcher), auto mode's block | `toolDenied`, its reviewer verdict parsed from `reason`, an unseen text a denial with no rule | `{}`, never `retry` |
| `SubagentStart` (no matcher) | `agentStart`, `agent_type` as the role; a same-role sibling waits first (the hold, below) | `additionalContext` |
| `UserPromptExpansion` (no matcher) | `promptExpansion`, `command_name` as the skill | `additionalContext` |
| `SubagentStop` and `Stop` (no matcher) | `agentStop`, the lead's with no agent; `running`: the `background_tasks` of type `subagent` with status `running` | nothing: any context or decision there keeps the agent going |
| `StopFailure` (no matcher) | `agentError`: `error` mapped to a neutral `error_type` (`CLAUDE_ERRORS`, an unseen one `unknown`), `detail` the `last_assistant_message`, else `error_details`, else "" | nothing: Claude ignores it |
| `SessionEnd` (no matcher, `timeout` 5 s) | `sessionEnded`, no agent; `reason` mapped to a neutral one, an unseen one `other` | nothing: Claude ignores it |

Every event names the session's `transcript_path`, and its `launch_dir`:
`CLAUDE_PROJECT_DIR` from the hook's env, which a `cd` leaves put. Every
event of the lead names its `lead_role`: under `--agent <role>` (or settings'
`agent`) Claude sends that role as `agent_type` with no `agent_id` on each of
the lead's hooks; with none, `lead_role` is null. The lead stays no `agent`. A `PreToolUse`,
`PostToolUse` or `PermissionDenied` names its `tool_use_id` as `call`. After its answer, flushed,
each `PostToolUse` and `PostToolUseFailure` appends the call's timing line
(`ToolCallEnded`) to `$XDG_STATE_HOME/agents/tool-calls/<UTC date>.jsonl`:
the raw `tool_name`, `duration_ms`, a Bash `command` cut to 200 characters,
`run_in_background`, and the failure's class: `Exit code N` from the first
line of `error`, `interrupted` from `is_interrupt`, else `_OTHER`. A line it
cannot write is lost silently: the answer and exit stay the same. A
`SubagentHandback` call
and a `SubagentStop` carry the subagent's `response_model`: the last
`message.model` of its whole transcript (`subagents/agent-<id>.jsonl`),
skipping `<synthetic>`, which Claude writes on lines it made itself, with no
`requestId`. A `SubagentStop` and the lead's `Stop` carry `requests`: each
request of the agent's whole transcript, the lead's its own file, once by
its last line per `requestId`. They are Claude's raw counts: `input_tokens`
without the cache, the cache writes and their 5m/1h split, `output_tokens`
with the thinking, and the thinking from
`output_tokens_details.thinking_tokens`, beside `timestamp`, `message.model`
and `effort`. A line lacking a time, model or count is no request. No event
carries a summed `usage`: a span's and a run's token totals derive from
`v_usage`, so the `Agent` result's `usage`, which per the hooks docs covers
the final request only, is never read. A log from before `v_usage` keeps
the totals its `span_ended` events stored, and `v_spans` falls back to them
per span. A
`SessionStart` appends `export STATE_SESSION=<session_id>`, shell-quoted, to
`$CLAUDE_ENV_FILE`, so the agents' own `state` calls name their session, then
`exec </dev/null`: a command that holds a `<` otherwise gets an open socket
nobody writes to, and `rg` with no path, `cat` or `jq` hangs. That line is no
plain assignment, so Claude's PowerShell tool would receive none of the
variables, `STATE_SESSION` included: never turn it on without moving the line.

Every subagent event names the agent's `prompt` (`agent.prompt`): the text
of line 0 of its own transcript, a `user` line whose `message.content` is
the spawn's prompt byte for byte. Claude's hooks never send the prompt, and
that format is undocumented: a line 0 that does not match, or none yet,
gives none. `probe-agents-hooks` pins that there is no line 0 yet at
`SubagentStart`: a worker binds by its prompt at its next hook.

**The hold.** At `SubagentStart`, before its hooks run, an agent waits until
3 s after the first start of its role in its session, so it reads the prompt
cache that first agent writes (`hold_sibling`). It works because an agent's
first request waits for these hooks: observed on 2.1.357 with a scripted API,
not in the hooks docs. The starts are in
`$XDG_STATE_HOME/agents/agent-starts/starts.json`, under a lock. It costs 3 s
a burst, and a resumed agent may wait too. A fault in it is silent and starts
the agent, with its context. An agent with no role never waits.

A stop's `final_message` is Claude's `last_assistant_message` when it sends
one, else the last text of the agent's own transcript tail, which Claude may
not have flushed yet. After a `SubagentHandback`, `last_assistant_message` is
that call's report, else the text the agent ended on: `probe-agents-hooks`
records both on 2.1.357. The changelog (2.1.353) says so too. Claude's hooks
docs disagree: they still say it is the closing text, not the report. The
kernel ends a subagent's span on `final_message` with no hand-back; a real
hand-back that follows (Claude re-prompts an agent that stopped without one)
replaces that end.

A hand-back's `SubagentStop` fires before its `PostToolUse` on
`SubagentHandback`. That order is undocumented: observed on 2.1.357, and the
reverse on 2.1.348. The kernel takes a hand-back at its `PreToolUse`, before
both.

The lead's `Stop` carries the `waits` of Claude's retry watchdog in its last
turn: no hook fires during one. The adapter reads the main transcript back
from its end to the turn's last prompt (a `user` line, not `isMeta`, not a
tool result). Each run of `system`/`api_error` lines is one wait: from the
first, to the next `assistant` line or else the last, its attempts the lines,
its status the last one's. That format is undocumented: a line that does not
match is skipped. The kernel records each as `watchdog_wait` in every run the
session is bound to. A subagent's waits are on no disk: its stop sends none.

The lead's `PreToolUse`, `Stop` and `SessionEnd` carry `messages`: what the
person said, read from the whole main transcript. `origin.kind` `human` marks
it, on a `user` line (id `uuid`) or, for one typed while the lead worked, on a
`queued_command` attachment (id `source_uuid`). That format is undocumented: a
line that does not match is skipped. `claude -p` marks none, so its events
carry none. A subagent's event names the lead's transcript too and carries
none. `probe-agents-hooks` pins the marks in a typed session
(`contract/interactive.py`, in tmux).

A `StopFailure` fires for a subagent too, and no `SubagentStop` follows
it; on the lead it replaces `Stop`. The kernel ends a failed subagent's
span as a stop with no hand-back, and records the error, and a session's
end, in every run the session is bound to.

`TaskStop` is the tool `stopAgent`; its input names the stopped agent as
`task_id`. A background agent its lead stops with it gets no `SubagentStop`,
and at a background agent's own `SubagentStop` it is still listed running.

`claude-sessions` (`claude_sessions.py`, exported as `sessions`, on no
session's PATH by its own name: `chief` wires it in, passes it through to a chief
session as `chief sessions`, and gives it to `state` to tell whether an agent's
session runs) is a second, read-only program on the adapter's transcript
parser: `alive`, `last-text` and `live`, for a program that drives sessions. It reads
`sessions/<pid>.json` under Claude's config dir, whose format is undocumented:
observed on 2.1.357, `procStart` is the process's start time (field 22 of
`/proc/<pid>/stat`), and `status` is `busy`, `shell`, `idle`, `waiting` (with
`waitingFor`) or not there yet. `messagingSocketPath`, when there, is the socket
SendMessage reaches the session by: `alive` prints it as `address`,
`uds:<path>`. `name`, when there, is the session's title. `statusUpdatedAt` is
when `status` last changed, in epoch milliseconds: `live` prints it as `since`,
in RFC 3339. A session is alive only when its pid runs with
that start time. Exit 1 is a proven no; an unknown shape or any failure exits
2, "cannot tell", so a Claude Code update that changes the format never reads
as "dead". Recheck the format on an update.

Only documented hook features, and no field outside Claude's hooks docs.

**No hook rewrites tool input (`updatedInput`): it denies with a reason.**
Auto mode reviews the input the agent wrote and refuses a rewrite, so every
rewritten spawn cost a resend and a cache miss (d3af793b, #343). Use it only
once a probe (`just probe-agents-hooks`) proves the rewrite costs neither.

### State hooks on Claude

The kernel's (`kernel/hooks.nix`, ADR 0016); what Claude gives them:

- **Binding.** `$XDG_STATE_HOME/state/bindings/<session_id>/<agent_id>` (the
  lead's `main`) holds the run id only: the `run <id>` line `state init`
  prints. The run store places the run at its worktree, and no pointer file
  exists. `PostToolUse` on `Bash` binds the caller
  when the command ran `state init` in this store, `state init --resume <run>` too, and
  records `session_started` (trigger `init`) when another session bound the run last. Its `agent` key names
  the subagent that ran it: a child run's lead, whose token rows `v_usage` then puts in that child run. A
  same-session `state init --resume <child>` with no handover since records none, so a fresh lead that
  resumes a child is not named. A spawned worker binds at its `SubagentStart` to the newest open
  span of its role no agent holds whose brief equals its `prompt`, and to
  that span's run; with no prompt yet, at its first later hook that names
  one, before a hand-back is recorded. Identical prompts of one role are
  interchangeable spans. No hook rewrites the spawn's input. On `Agent`,
  `tool_response.agentId` binds a worker still unbound to the span its
  spawn's `tool_use_id` opened. It fires at launch for a background spawn,
  after the hand-back for a foreground one. A hand-back seen before any
  bind is stashed in `handback-<agent_id>.json` and recorded at the bind.
  Each bind logs `span_bound`.
- **Resolution.** A hook acts on the caller's bound run; only the lead falls
  back to its `cwd`, the live run the store places at that worktree. A
  subagent's `cwd` is its spawner's. Once the bound
  worktree is removed (its PR merged), the caller's hooks stay quiet. A reply
  about a run starts `run <id>: `, an error too; only an error before any
  run is known names none.
- **Deny.** `PreToolUse` on `Bash`: a `state` call that reads a run (not
  `init`, `init --resume` or help) whose directory, the `cwd` or a `cd <dir>` before it, is in another git
  worktree than the one the store places the bound run at is denied with
  `fix: cd <that worktree> && state ...`. Reading another run, `show`, `pending` or `brief` too, is that run's
  agent's job. A command the simple reader cannot follow passes. Once
  another session's `state init` bound the run (its latest `session_started`
  with trigger `init`), the old session's `state` calls are denied with
  `was taken over by session <s> at seq <n>` and a `fix:` line that says to
  stop, no `cd`. A root session's `state init --parent <run>` naming its own
  bound run is denied (`ownChildInit`): its fix is to spawn the child's role
  with that line. A subagent's is not. A subagent's `chief`, `state chief` or relayed `state answer`
  (a code, `--said` or `--quote`) is denied, bound to a run or not (`chiefOnly`); its
  plain `state answer <qid> <text>` and a `chief ... --help` are not. It is read past leading assignments and
  `shellPrefixes` (`timeout`, `nice`, `xargs`...), as Claude Code
  [strips those](https://code.claude.com/docs/en/permissions.md) before it
  matches an allow rule: `Bash(chief *)` approves `timeout 30 chief merge`.
  It stops mistakes only: `docs/harness/GUARDRAILS.md` lists what passes.
- **Guard.** Part of `route`, which also runs `PreToolUse` on `Edit`,
  `Write` and `Agent`. A lead bound to no run (a role that leads a flow,
  spawned or the root session's `lead_role` as `claude --agent review-lead`
  starts it, or an agent that began a lead skill, marked by **Begin** in its
  slot's `lead-<agent_id>`) is denied `Edit`, `Write`, `Agent` and a `Bash`
  `git commit`, `git push`, `gh pr create` or `gh pr merge` (any command of a
  compound, `git -C <dir>` too), with its lead skill's `state init` line as
  the fix (`initFixes`); in a worktree whose live run binds no session, a
  `fix: state init --resume <run>` line comes first and the new-run line
  second. A spawned lead's fix is its prompt's `state init` line; a root
  one's is its flow's own `state init` line. An interactive root, started
  as no role, is never gated by role. Reads, research, `state` and a
  command the reader cannot follow pass; other agents are never guarded.
  `NotebookEdit` is not guarded: naming it would grant it to every editing
  role.
- **Begin.** `SubagentStart` tells a lead role, and a review-lead at a
  review fork, its run starts at the `state init` line in its prompt. A
  worker in a run gets the brief of the span it binds by its prompt
  (**Binding**); with no prompt, the one open span of its role no other
  agent holds. A brief over the 10,000-unit context cap prints the
  `state brief` command that reads it. A worker it cannot bind yet gets
  nothing: its prompt is its brief. An agent already bound keeps its job.
  With no run in its cwd, a worker gets nothing either.
  `UserPromptExpansion` of a typed lead skill (`/engineer`,
  `/10x-engineer` or `/architect`), and `PreToolUse` on `Skill`
  naming one, tell it to begin with `state` and mark it a lead. The typed
  expansion's `command_args` are stashed as the run's goal, logged when its
  `state init` binds; `resume <run>` never is.
- **Denied.** `toolDenied` comes from two Claude events: a `PreToolUse` a guard
  denied, one per denying hook, and auto mode's `PermissionDenied`. Each is one
  `tool_denied` line, keyed by its `tool_use_id`, in the caller's bound run,
  else the run the session's lead is bound to, never the `cwd`'s. A denial by
  `state-handback`, `state-spawn`, or `state-route` of a bound lead's spawn is
  skipped, as that refusal is logged already. A settings deny rule or the
  person's "no" at a prompt fires no `PermissionDenied`: no line.
  `adapter/test_guards.py` reads the lines back from the store: the
  dispatcher drops a recorder's output, so its failure shows nowhere else.

### Resuming a subagent

`SendMessage` continues a subagent that handed back, its context kept
([resume subagents](https://code.claude.com/docs/en/sub-agents#resume-subagents)).
Probed on 2.1.357: `probe-agents-hooks` pins it with a subagent lead that
resumes its own subagent. It does not pin a bullet dated 2.1.348:
that one is unprobed on 2.1.357.

- 2.1.348: only a caller whose tool list holds `SendMessage` may send; else it
  is refused, with no `PreToolUse`. `STATE_CONTINUER` names the tool.
- The resume fires a second `SubagentStart` with the same `agent_id` and
  the same `session_id`. The kernel opens the continuation span there.
- 2.1.348: the resumed agent runs beside its caller. Its report rides the caller's
  next tool result: no wake turn. A caller that ends its turn orphans it,
  and its report goes to the top session. No timeout ends it, and only the
  top session may `TaskStop` it: `state await` bounds the wait instead.
- One `state await` call blocks 100 s at most (`awaitFor`): under the Bash
  tool's 120 s default timeout, which moves a command to the background
  rather than ending it. The lead calls it again in the foreground.
- `SubagentStop` fires again on each nudge of an agent that ended without
  a hand-back, so a second one does not mean done. Its `PostToolUse` on
  `SubagentHandback` does.

### The lead's sleeper

`wake/` (`claude-wake`) is Claude-only, an `asyncRewake` entry of its own on
`Stop` and `StopFailure`: the vendor-free adapter cannot carry a Claude field,
and OpenCode's plugin would block on it. It runs `state wake arm`, sleeps past
the stall threshold (`kernel/stall.json`), then `state wake check`, whose exit
2 alone wakes the lead.

It sleeps in 10 s polls of `state wake ended`, which exits 0 once a span the
lead spawned ended since the newest arm; the sleeper then exits 0. Claude
Code runs an asyncRewake hook inline in a text `-p "<prompt>"` session, the
turn open until it exits, so the child's notification would wait out the
sleep. Exiting lets it start the lead's next turn, whose `Stop` arms again.
Only a child's end exits early: no other event is sure to start a turn. A
child that ends just before the arm, its notification still in flight, is
not seen: that turn waits the full sleep, as before.

The sleeper is on by default in every session: it keeps a stalled lead
moving and its cache warm. `KATEGORY_WAKE=off`, that exact value only, makes
it exit 0 at once, with no arm and no sleep. It is for a headless
`claude -p` caller: there the hook holds the session open after the last
answer, so the process would not exit until the sleep ends (~31 min). No
mode detection: no sure signal tells a headless run from a Remote Control
one, which must keep its sleeper.

### Secret files

The `Read` deny rules and the shell's `secret-guard` are in
`claude-code-codegen.md` ("Secret file guard").
