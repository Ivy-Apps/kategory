---
paths:
  - "frontend/**"
  - "adapters/agents.nix"
  - "kernel/*.nix"
  - "kernel/features/processes/hooks/**"
  - "kernel/app/App/Route.hs"
---

## Agents frontend

**`frontend/` is the source language and the frontend of the agent
compiler. It names no vendor, no host and no `$HOME` path, and installs
nothing.** Why, and how a backend consumes it: `docs/adr/0011-agent-compiler.md`.

Nothing in `frontend` may reach a backend, even through another folder. Deslop's
`the-frontend-knows-no-backend` lists all it may import.
`adapters/agents.nix` is its only adapter: it injects `playwright`'s `qa`, the
host's `secrets` and any `flake = false` skill source as `externalSrcs`.
It also passes `profiles = { local, factory }`, the caller's profile lists:
the slots `local` and `factory` each become the fold of their list, for every
reader. kategory ships no profile for either, so an absent key is empty; an
unknown key throws.
`checks.flake-lib` proves each key reaches exactly its flavors.

### Source

Each folder has its own rule, loaded when you work in it:

| Folder | Holds | Rule |
|---|---|---|
| `instructions/`, `lib/` | prose every agent gets; the laws | `agents-lib.md` |
| `profiles/<name>/` | one vendor-free setup | `agents-profiles.md` |
| `roles/<name>/` | one subagent role | `agents-roles.md` |
| `skills/` | the skill catalog | `agents-skills.md` |
| `mcp/` | the MCP catalog | `agents-mcp.md` |
| `hooks/` | hook declarations, the neutral contract and dispatcher | below |
| `flows/` | `steps.nix`, the step table the kernel and the roles derive from | below |
| `vale/` | `vale-house`: vale with the house prose style, its samples and check | `vale/default.nix` |

`default.nix` is the surface: `profiles`, `fold`, `renderLead`, `renderRole`,
`renderLeadByRole`, `roleStart`, `manifest` and `holds` (`lib/manifest.nix`),
`fenceFixture` (the path of the shared markdown fence cases),
`skills`, `ctx`, `state`, `kernel` (the `state` package), `guards`, `hooks`,
`roles`, `budget`, `homePathPattern`, `check`, and `mkProfile`, `mkFragment`
and `mkInstructions`, which build a host's own profile from a `profile.nix`.
`checks.agents` proves every law and every
rejection, and holds the blocks the skills paste, each role's Fuel rows included, equal
to `state render` (`kernel/rendered.nix`). Such a block is kernel output:
change its kernel source behind `state render <name>`, never the pasted text.
`checks.agent-context` pins every text an agent is given, in
`apps/agent-context/contexts.lock`; `just agent-context --update` shows a
change and writes the lock. `just agent-context <name>`, such as
`role/researcher`, prints all that agent reads, the client's own text included.
`checks.claude-delivery` and `checks.opencode-delivery` prove the texts arrive
(`agents-backend.md`, Delivery).

`homePathPattern` is the one grep pattern a path into the user's `~/.claude`
hits. Each backend's `relocate.sh` takes it to prove its relocated files name
none. Its hit and miss cases are the `home-paths` check, which also proves the
kernel prints none: step text and kernel output never pass through
`relocate.sh`.

### Kernel

The Haskell `state` and `state-hook` are their own top folder, `kernel/`:
`kernel-architecture.md`. It covers the ranks, the layers, the run store, and
how to add a feature, a step or a role that leads a flow.

### Hooks

`hooks/default.nix` types a hook module, `hooks.<name> = { on; tools; command;
order; }`, with the module system: every option `uniq`, events and tools from
`vocabulary.json`, so a duplicate name or an unknown event, tool or field is an
eval error. A profile's `hooks` lists module files; `fold` turns them into each
event's hooks in order. `agent_hook.py` is the neutral contract and the
dispatcher a backend's adapter calls once per event: deny wins, contexts join,
rewritten input reaches the next hook, and so does `denied`, whether a hook
before it denied the call. A hook fails open and tells, but a `toolDenied`
hook's failure is dropped: the agent has its answer. `toolDenied` is a blocked
call, one event per blocker with its own `reason`, sent after the answer is
flushed. Its `denier` is a `guard` (any hook that denied) or the harness's own
`reviewer`; its `denied` is the shell command as asked, or another tool's name
without its input. A backend
fills `history`, `context`, a subagent's `agent.prompt` (the text it was
spawned with, the kernel's bind key), `response_model` (the
model that answered, `gen_ai.response.model`; null when only the requested
one is known), a stop's `final_message`
(its closing text, no hand-back), its `waits` (the harness's retry waits
in its last turn), what the person said so far (`messages`, the lead's alone,
on `beforeTool` and `sessionEnded` too) and its `requests` (each model request once, in the
harness's own token kinds, `source` `hook` or `plugin`; no session or agent,
the stop's own) from what the agent did, so a hook keeps no
state and reads no vendor file. A backend sends no git state: the kernel
reads a subagent's worktree and commits itself, at its spawn and its end
(`state slice worktree`, else a `Worktree:` prompt line). `call` is the harness's
tool call id (OpenTelemetry's `gen_ai.tool.call.id`). Beside the wire, the
Claude Code backend logs each tool call that ended, a failed one too, as one
`ToolCallEnded` line (OpenCode writes none yet): the harness's own tool name, its duration and an error
class, never error text, appended to the day's file under
`$XDG_STATE_HOME/agents/tool-calls`. No hook sees it, and a log it cannot
write changes no answer. Besides the tool events, `agentStart` (a subagent
starts) and `promptExpansion` (a typed `/skill`) only add context, and name no
tools; `agentStop` (any agent stops, the lead too) names none either, and its
hooks run for their effect alone: what they print is dropped. So do
`agentError` (an agent's request failed for good: no `agentStop` follows) and
`sessionEnded` (the session ended); their kinds and reasons are
`vocabulary.json`'s `errors` and `endReasons`. The tool
`stopAgent` is one agent stopping another. The state hooks are `kernel/hooks.nix`, run by the Haskell
`state-hook`: each finds its run through the agent's binding, at any depth,
and three deny. `route` refuses a `state` call aimed at another run, a
subagent's `state init` with no parent, a root session's `state init` of a
child of its own run, a subagent's `chief`, `state chief` (not its `--help`) or
relayed `state answer` (a code, `--said` or `--quote`) (mistakes only: `docs/harness/GUARDRAILS.md` lists what passes)
and a lead's write before its `state init`. `handback` refuses a worker's hand-back whose line 1 opens with
no token, once per agent: the worker calls again, and its retry goes through.
`spawn` refuses, in a spawner's run, a spawn its ready list does not admit.
Why: `docs/adr/0016-hooks-drive-the-state-record.md`.

`hooks/guards/` holds the guards, Python programs on the contract that stop an
agent's accidents: `secret-guard`, `read-guard` and `wait-guard` deny a shell
or read call, in that order, and `context-guard` adds the context budget
notice after any tool. `guards/hooks.nix` is the hook module the base profile
lists; a host with no secret files gets no `secret-guard`. Each guard's rules
and hint are its docstring, its scenarios its test. They fail open: input a
guard cannot read prints nothing. A guard denies with a reason and never
rewrites the call (`updatedInput`): why in `claude-code-hooks.md`.

### Laws

**Every combinator is a monoid that throws on a conflict, never
last-writer-wins.** A misspelled field, an unknown name or one key with two
values is an eval error, because a backend's format may ignore it and a
dropped field can widen what an agent may do. Detail: `agents-lib.md`.

### The ladder

**A role reads only its own folder and any `shared/` at or above it, never
another role** (Deslop `roles-climb-the-ladder`). Prose moves to `shared/` at
its second reader, never in anticipation, and back out when one is left. A
role reaches `shared/` prose through a step row's `prose`, or, for
`roles/shared/common.md` that every role reads, through the base profile's
`forRole`.

### Size budget

**`budget.json` holds ceilings, in tokens, on what every agent carries**, named
by no vendor: each flavor's instructions, `shared` (the instructions every role
starts with, counted once), each role's own instructions with what it preloads
and reads, and this repo's root `CLAUDE.md`. A token is ceil(bytes / 4).
`checks.claude-config` and `just skill-budget` fail above them with an `OVER`
line per row in the log; `just skill-budget` prints the table. A ceiling sits
10-15% above its measured size. Raising a ceiling is
allowed, and is the visible diff that makes the cost a decision. Keep root
`CLAUDE.md` small: detail belongs in a `.claude/rules/` file.
