# Hooks drive the `state` record; PR state comes from GitHub

## Context

A run's record must not depend on the model remembering to write it. Run
33c5fcbd, an `/engineer` run with `state` and no hooks, made no `state`
call for its first 61 minutes, retyped 5 hand-backs by hand (one failed to
parse) and ran its last two steps with no call at all. What the model
forgets is mechanical: a hand-back's status and head, a spawn, a PR. A
program derives each from the tool call.

## Decision

```mermaid
flowchart LR
  A[agent tool call] --> H[hook event]
  H --> D[agent_hook dispatcher]
  D --> S[state-hook]
  S --> K[(run store)]
  S --> C[context or deny]
  C --> A
```

- **Hooks write every record a tool call gives.** The state hooks are
  `kernel/hooks.nix`, each running `state-hook <name>`:
  `resume`, `spawn`, `handback`, `bind`, `route`, `begin`, `stop`, `sent`,
  `context` and `denied`. What each records, on which event, is the table at
  the top of `Processes.Hooks.Logic.Hook`, the one source. Each does nothing
  for an agent bound to no run, or for a run that is over. They inject `state`
  context where it is used.
- **`denied` logs a blocked call wherever it can.** An agent with no run of
  its own logs in the run its session's lead is bound to, and a run that is
  over takes the row too. A denial the kernel's own hook logged already is
  skipped (`Processes.Hooks.Logic.Denied`). It says nothing: the call has its
  answer.
- **What stays manual** is what only the model decides: the Fuel, a step's
  outcome that is a choice (confirm or adjust, which findings, CI green or
  red), a question's kind and ruling. `state next` advises each.
- **Fail open and tell.** A hook that fails, or a `state` refusal, lets the
  call go on and adds the error or the refusal's `fix:` line to the agent's
  context. No hook rewrites a call. The `sent` hook says nothing when it
  fails: chief never asked for that record and has nothing to fix.
- **On Antigravity a failed translator denies.** There a program translates each
  event of `agy` to the contract and back. `agy` runs the tool on any answer but
  a clear deny, and runs without hooks in silence. So a tool call whose
  translator crashes, hangs or is missing is denied. A shell command exits 97
  when no hook of this launch has answered in its conversation. The launcher's
  supervisor stops an `agy` that answers without our hooks. One guard that
  crashes inside the dispatcher still lets the call through, as on every vendor.
  A file edit can still run in the moment before the supervisor stops `agy`.
- **Three hooks deny, each to prevent a wrong or missing record.** The
  deny's reason says what to do instead.
  - `route`: a `state` call aimed at another run than the agent's; one of a
    session whose run another session took over since; a subagent's
    `state init` that would start a user's run; a root session's
    `state init --parent` naming its own bound run, which would leave that run
    with no lead; a subagent's `chief`,
    `state chief` (its `--help` passes) or relayed `state answer` (a code, `--said` or `--quote`), its lead's
    alone; a lead's write before its
    `state init` (an edit, a commit, a push, a PR opened or merged, a
    spawn); a spawn its run holds back while it drains for a handover
    (`Processes.Handover.Logic.Spawn`).
  - `spawn`: in a run whose spawner starts its spawns, a spawn its ready
    list does not admit; in any run, a verifier whose prompt is not its
    brief. Each is logged as `spawn_refused` in the same write.
  - `handback`: a worker's hand-back whose line 1 opens with no token, once
    per agent (`handbackVerdict`). The worker fixes it itself; its retry goes
    through.

  Reads, research and `state` pass. A shell command the simple reader
  cannot follow passes: the guard is a nudge, not a sandbox.
  [GUARDRAILS](../harness/GUARDRAILS.md) lists what hides a
  subagent's `chief` from it.
- **Read GitHub, record into the log.** `state next`, `state show` and
  every state hook read `gh pr view` for the run's PR, then append only the
  event the run waits for (`due`, [ADR 0014](0014-pure-core-event-sourced-flow.md)).
  Anything else appends nothing, so a sync twice is a sync once. A run's
  PR is its branch's; a round on an existing PR (`state init --pr <url>`)
  reads that PR by URL.
- **Offline is not a failure.** No `gh`, a 10 second timeout or an error:
  the log is used as it is, and the output says `PR sync skipped - <why>`.
- **A run is bound to its branch.** The hooks go silent, cheapest check
  first, when the run is over, HEAD is on another branch than its draft
  PR's, or the PR is merged or closed.
- **Bindings, not the cwd, find a run.** A subagent's hook `cwd` is its
  spawner's folder, and no payload field names a subagent's spawner. So
  `$XDG_STATE_HOME/state/bindings/<session>/<agent id or main>` holds the
  run id only. The run store places the run at its worktree. An agent
  binds itself by its own `state init`, or by `state init --resume <run>`.
  A worker binds at its start to the open span of its role whose brief
  equals its prompt, else at its first later hook that names the prompt;
  its spawner's after-spawn hook binds it too. A hand-back seen before any
  binding is recorded once it exists. No hook rewrites the spawn's input. Only the main session
  falls back to its cwd. Every reply names its run: `run <id>: ...`.
- **Idempotent records.** A hook record is keyed on a hash of its run,
  agent, role and message, so a hook that fires twice appends once (ADR 0014).
  A hand-back's `Gap:` or `Decided:` line is keyed on its run, agent, role,
  event type and line, so a retry logs it once. A line piped with no agent id
  equals the same role's same line from any agent. A gap's area is not
  compared, as the run may have moved on.
- **A vendor-free hook layer.** `frontend/hooks/` declares hooks
  with the Nix module system (`hooks.<name> = { on; tools; command;
  order; }`, events and tools from `vocabulary.json`). A hook is a program
  on a neutral contract: one event in as JSON, one result or nothing out
  (`agent_hook.py`). One dispatcher per event runs the matching hooks in
  `order` and folds their results as a monoid: deny wins, contexts join, a
  rewritten input reaches the next hook. After the answer, each blocker of a
  call becomes its own `toolDenied` event. `.claude/rules/agents-frontend.md`
  holds the details.
- **Each backend maps its events onto the contract.** Claude Code's mapping
  and adapter are `backends/claude-code/codegen/hooks.nix` and
  `.claude/rules/claude-code-hooks.md`. Antigravity's are
  `backends/antigravity/hooks/`.

## Consequences

- The skills teach what each hook adds and keep only the records the lead
  decides. `state help`, `show` and `next` still work by hand.
- The guards (`frontend/hooks/guards/`) run on the same contract, so every backend
  gets them.
- Vendors differ in hook order and in who wins a rewrite; the dispatcher
  makes them the same. The OpenCode backend reuses every hook through its
  plugin (`backends/opencode/plugin/`), the Antigravity backend through its
  translator.
- A review run a user starts is strict and names no hand fallback
  ([ADR 0026](0026-strict-review-runs.md)).

## Considered options

- **Read PR state from the lead's shell commands** (a `pr` hook lexing
  `gh pr create`). Rejected: it missed a PR made any other way and took a
  PR body that mentions `gh pr ready` for the command.
- **One settings entry per hook, no dispatcher.** Rejected: order and input
  rewrites would differ per vendor.
- **Claude-native hook commands.** Rejected: an OpenCode backend would
  rewrite every hook.
- **A Stop hook refusing "done".** Rejected: a refusal that blocks work
  costs more than one that tells. The kernel refuses an event off its flow
  instead (ADR 0014). Antigravity's translator asks once more at a stop, and only
  for a blank last text or a hand-back a hook denied: `agy` has no hand-back tool
  to deny. The next stop goes through.
