---
paths:
  - "programs/agents/**"
  - "adapters/agents.nix"
---

## Agents frontend

**`programs/agents/` is the source language and the frontend of the agent
compiler. It names no vendor, no host and no `$HOME` path, and installs
nothing.** Why, and how a backend consumes it: `docs/adr/0011-agent-compiler.md`.

Prefer a deterministic program over an agent instruction, unless it limits the
agent or forces a chain of commands: `docs/adr/0013-deterministic-programs-over-instructions.md`.

Nothing in `programs/agents` may reach `programs/claude-code`, `opencode` or
`codex`, even through another program (Deslop `agents-name-no-vendor`).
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
| `kernel/` | the Haskell `state` and `state-hook` | below, `tech-checks.md` |
| `vale/` | `vale-house`: vale with the house prose style, its samples and check | `vale/default.nix` |

`default.nix` is the surface: `profiles`, `fold`, `renderLead`, `renderRole`,
`skills`, `ctx`, `state`, `kernel` (the `state` package), `guards`, `hooks`,
`roles`, `budget`, `homePathPattern`, `check`, and `mkProfile`, `mkFragment`
and `mkInstructions`, which build a host's own profile from a `profile.nix`.
`checks.agents` proves every law and every
rejection, and holds the blocks the skills paste, each role's Fuel rows included, equal
to `state render` (`kernel/rendered.nix`). Such a block is kernel output:
change its kernel source behind `state render <name>`, never the pasted text.

`homePathPattern` is the one grep pattern a path into the user's `~/.claude`
hits. Each backend's `relocate.sh` takes it to prove its relocated files name
none. Its hit and miss cases are the `home-paths` check, which also proves the
kernel prints none: step text and kernel output never pass through
`relocate.sh`.

### Kernel

**`kernel/` is a pure core behind a thin `effectful` shell: every IO action
is an effect, an `Effects.*` module with its IO interpreter in the same file,
and tests run the shell on the doubles in `test/<feature>/Doubles/`.**

The kernel is one cabal package, `kategory`, with one internal library per
feature, `library <feature>` in `kategory.cabal`. Each library builds from
its own feature dir. A module keeps its name below its
dir, so `State.Run.Id` is `flows/State/Run/Id.hs`: the name does not give the
dir. The paths below drop the feature dir.

| Feature dir | Modules | Holds |
|---|---|---|
| `category/` | `State.Category.*`, `State.FlowName`, `State.Show` | types, flow terms, graph, Fuel, meters |
| `flows/` | `State.Step.*`, `State.Flow.*`, `State.Role`, `State.Table`, `State.Artifact`, `State.LineCounts`, `State.Requirement(.Id)`, `State.Run.Id`, `State.Review.{BodyKind,Reviewer,Seed}` | the step layers and their `Catalog`, the named flows (roles under `Role/`), the roles that lead them, the step table, the ids the higher features share |
| `review/` | the other `State.Review.*`, but `Report` | findings, review hand-backs, the review's packet and render |
| `run/` | `State.Run.*` but `Id`, `State.Review.Report` | log, codec, fold, who answers (`Ask`), the work graph |
| `protocol/` | `State.Protocol.*` | advice, hand-backs, hooks, the `record` grammar |
| `effects/` | `Effects.{Clock,Console,Environment,FileSystem,Random}`, `Effects.Backoff` | the base effects; the pure jittered retry backoff |
| `log/` | `Data.*`, `Effects.Store.*`, `Effects.Log`, `State.Cli.Query` | the run store, its rows and queries |
| `cli/` | `State.Cli.*` but `Query`, `Effects.{Ctx,Gh,Git,Listener}` | commands, views, the effect shell, the OTLP listener |
| `upgrader/` | `Upgrader.*` | `upgrader-detect` and `upgrader-scrub`: read a repo, not a run |

A feature imports its own modules and the features below it in this DAG,
never one above:

```text
category <- flows <- review <- run <- protocol <- log <- cli
            flows <- effects <- log
                     effects <- cli
```

`upgrader` stands apart: it depends on no feature and none on it.

Cabal and `ArchitectureSpec` enforce the DAG together. Each library's
`build-depends` lists the `kategory:<feature>` libraries it imports, and
cabal refuses an import from any other. `ArchitectureSpec`'s `allowed` is
the one table of each feature's allowed deps, and `featureDir` names each
library and its dir. A feature has two parts: its code, `library <feature>`
from `<feature>/`, and its specs, `library <feature>-testlib` from
`test/<feature>/`. Its laws: the libraries are exactly these two per
`Feature` plus the shared `testlib`, each builds from its own dir, code
depends only on the code of features in `allowed`, and specs only on
`testlib` and either part of their own feature or one in `allowed`. The
shared `testlib` depends on `effects` alone. Each feature has its own
`test-suite <feature>-test`, and `unit-test` depends on every testlib. A
new feature needs a `Feature` case and both library stanzas and its suite
in `kategory.cabal`: `kernel/default.nix` reads its libraries from there.
The spec also
refuses IO or effects outside the `Effects.*` modules and `State.Cli.Shell`,
but in `upgrader`, whose plain IO lives in `Upgrader.Shell`.
It keeps the module-name layers apart too, lowest first: `State.Category.`
and `State.Step.`, then `State.Flow.`, `State.Role` and `State.Table`, then
`State.Run.`, `Data.`, `State.Protocol.` and `State.Cli.`.

A run appends its events to the kernel's run store: one SQLite database,
`$XDG_STATE_HOME/state/kernel-v2.db`. Each event type has its own
`schema_version`, stored beside its payload (`State/Run/Codec.hs`). `Data/`
maps events to rows, and only `Effects/Store/` speaks SQL. `state dump <run>`
prints the raw rows. The session analyzer `programs/agents/analyze/analyze.py`
reads the events, so a format change updates it too. The step table is `flows/steps.nix`, handed
to the kernel as JSON (`State/Table.hs`) and to the roles, whose capabilities
and skills derive from it (`lib/derive.nix`). Why: ADR 0,
`docs/adr/0000-index.md`.

A flow is a term of `Flow s i e o` (`State/Category/Flow.hs`), `s` its
structure (`Shape`), built from a small core (`Do`, `Id`, `:>`,
`Case`, `Exit`, `Catch`, `Loop`, `Capped`, `Fork`, `Await`, `Each`,
`Scope`, `Handle`), each word with a law in `LawsSpec`. A named flow
composes the blocks of `State/Flow/Block.hs`, glued by the library in
`State/Flow/Combinator.hs` (`choice`, `choiceLoop`, `skippable`,
`parallel`, `upTo`). A flow effect (Pick, Ask, Await) is an `Eff`
with its `Handler`, answered purely in `State/Run/Fold.hs`; an IO effect
is an `Effects.*` module, run by `State/Cli/Shell.hs`. The words, their laws and
the drawn flows: `docs/harness/FLOWS.md` and
`docs/harness/CATEGORY-THEORY.md`.

How to extend it; the compiler and `parseSteps` name what is missing:

- **A step:** a constructor in its layer's module under `State/Step/` (its
  `Sing`, `Sig` and `Outcome` cases), its row in `flows/steps.nix`, and its
  arm in `State/Run/Fold.hs`'s match on `Layer` if its outcome carries data.
  A step a lead records by hand also needs an entry in `recordables` in
  `State/Protocol/Record.hs` (the CLI parser). A step a Fuel may skip goes
  inside a `skippable`.
- **A layer:** its module under `State/Step/`, with its `Raises`, then in `State/Step/Catalog.hs`
  a `Layer` constructor, a `KnownLayer` instance and an entry in `layers`, then
  the arms the compiler asks for.
- **A branch:** a step whose `Sig` out is a labelled sum, `'( 'PR,
  'Nothing, 'Sum '[ '("done", 'PR), '("skipped", 'PR)])`, its outcomes on
  `'Took "<label>"` legs, then a case after it: `Do Ready :> Case (#done :->
  Id :& #skipped :-> Id :& End)`. The labels are the event names. A
  branching step has no exit and plain summands; `Loop` refuses a sum, so
  close the branches with a `Case` first. The agent's own pick is a
  `choice`, no step of yours.
- **A role that leads a flow:** a `FlowName` constructor in
  `State/FlowName.hs`, its `role` arm in `State/Role.hs` (name, flow, rung), the name in `flowNames` of
  `flows/default.nix` and in a row's `flows` in `flows/steps.nix`. A worker
  role is only a row's `runner`.

### Hooks

`hooks/default.nix` types a hook module, `hooks.<name> = { on; tools; command;
order; }`, with the module system: every option `uniq`, events and tools from
`vocabulary.json`, so a duplicate name or an unknown event, tool or field is an
eval error. A profile's `hooks` lists module files; `fold` turns them into each
event's hooks in order. `agent_hook.py` is the neutral contract and the
dispatcher a backend's adapter calls once per event: deny wins, contexts join,
rewritten input reaches the next hook, and so does `denied`, whether a hook
before it denied the call. A hook fails open and tells. A backend
fills `history`, `context`, a subagent's `agent.prompt` (the text it was
spawned with, the kernel's bind key), `response_model` (the
model that answered, `gen_ai.response.model`; null when only the requested
one is known), a stop's `final_message`
(its closing text, no hand-back), its `waits` (the harness's retry waits
in its last turn) and its `requests` (each model request once, in the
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
subagent's `state init` with no parent, a subagent's `chief`, `state chief` or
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
