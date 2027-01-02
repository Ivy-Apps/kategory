# Architecture

| Part | In one line |
|---|---|
| [The logic ladder](#the-logic-ladder) | a rule that belongs in code lives on the most testable rung that can hold it |
| [Kernel layers](#kernel-layers) | `state` in layers; only the shell does IO |
| [The agent compiler](#the-agent-compiler) | one vendor-free config compiles to each client's files |
| [Roles derived from the step table](#roles-derived-from-the-step-table) | no role's tools are written by hand |
| [ADR 0](../adr/0000-index.md) | the decisions behind it, one line each; this page does not repeat them |

## The logic ladder

The ladder is the lower four levels of the reliability pyramid, drawn in
the [README](README.md#the-reliability-pyramid). Above it sits each
project's own CI, outside the harness.

The vision's principle
[Text first, code once understood](../../frontend/VISION.md#principles)
says when a rule belongs in code. It then lives on the first rung that can
hold it. Each rung down is less deterministic and harder to test.

| Rung | Where | How it is tested | Example |
|---|---|---|---|
| Pure kernel | Haskell modules with no IO | property, law and golden tests | the next action, `state next` ([`advise`][advise]) |
| Effect shell | [`App/Shell.hs`][shell], `App/Shell/` and `Effects/` | the shell's tests on in-memory doubles | read the PR state from GitHub, append to the log |
| Hooks | [`kernel/hooks.nix`][kernelhooks], [guards][guardshooks] | hook and guard tests; works only when the client fires it | record a spawn before the subagent starts |
| Prose | skills, roles, instructions | only by a model reading and obeying it | how to split a plan into slices |

What follows from the ladder:

- The kernel is the source of truth. Prose may repeat a kernel rule as
  context, never contradict it.
- Hooks are thin adapters that call the kernel, and best effort: no skill
  assumes a hook fired ([GUARDRAILS](GUARDRAILS.md#hooks-fail-open-they-are-not-a-security-boundary)).

The rule: [`.claude/rules/agents-logic-ladder.md`](../../.claude/rules/agents-logic-ladder.md),
refining [ADR 0013](../adr/0013-deterministic-programs-over-instructions.md).

## Kernel layers

```mermaid
flowchart BT
  shared["shared: Fuel, ids, JSON, git, GitHub, the clock"]
  engine["engine: flow terms, their graph, the work graph, the store"]
  facts["facts: one feature per kind of state, such as review or questions"]
  flows["flows: the named flows and the blocks they share"]
  run["run: the event log, its fold, the step table, the roles"]
  processes["processes: join facts: hand-backs, hooks, handover, steps, roadmap-commands, roadmap-start, roadmap-watch, autonomous, chief, poster, relay. Also evals, which judges eval runs and reads of the facts only how a review is written"]
  app["app: commands, advice, the effect shell, render"]
  shared --> engine
  engine --> facts
  facts --> flows
  flows --> run
  run --> processes
  processes --> app
```

The kernel is `state` and its hook entry point `state-hook`
(`kernel/`). Each box is a rank. The arrows show the design: a module imports
only its own rank or a lower one, and a fact never imports another fact.
Deslop holds the ranks and layers ([`kernel.yaml`][kernelrules]). Inside a
feature, the code is split again into layers, such as `Data/Stored/`, `Logic/`
and `Workflows/`. A module's name gives its folder:

- `App/`, `Run/`, `Engine/` and `Shared/` are under the folder of that name,
  such as `kernel/run/Run/Fold.hs`.
- `Facts/`, `Flows/` and `Processes/` are under `kernel/features/`, one folder
  per feature, such as `kernel/features/facts/review/Facts/Review/`. A
  process's saved types are in its `stored/` folder.

The kernel is one cabal package, `kategory`, of internal libraries. The rules
for ranks, layers and libraries, and what the code does not follow yet:
[`.claude/rules/kernel-architecture.md`](../../.claude/rules/kernel-architecture.md).

| Rank | Holds | Start reading |
|---|---|---|
| `Shared/` | what every rank uses: Fuel, ids, JSON, the base effects | [`Fuel.hs`][fuelhs] |
| `Engine/` | the model: artifact types, typed steps, the `Flow` term, its graph, meters and combinators (`Graph/`); the generic work graph (`Plan/`); the store (`Store/`) | [`Flow.hs`][flowhs], [`Combinator.hs`][combinator], [CATEGORY-THEORY](CATEGORY-THEORY.md) |
| `Facts/` | one feature per kind of state, with its saved types and concrete steps (`Data/Stored/`), its rules (`Logic/`) and its text (`View/`): questions and the authority table, reviews, the kinds of work (epic, tasks, slices), the roadmap | [`Authority.hs`][authority], [`Evolve.hs`][evolve] |
| `Flows/` | the blocks every flow shares and the named flows, each in `Logic/Flow.hs` (engineer, 10x, architect, upgrader, and chief for the fleet) | [`Block.hs`][block], [`flows/`][flows], [FLOWS](FLOWS.md) |
| `Run/` | the log's events, their codec, the fold that turns a log into state, the catalog of steps, the step table, the roles that lead the flows | [`Fold.hs`][fold], [`Catalog.hs`][catalog], [RUN-LOOP](RUN-LOOP.md) |
| `Processes/` | what joins several facts: hand-backs, hooks, handover, steps, roadmap-commands, roadmap-start, roadmap-watch, autonomous, chief, the poster, the relay that opens the next agent in a new tab | [`Hook.hs`][hook] |
| `App/` | the command line, the effect shell, the next action, the record grammar, the Mermaid render | [`Command.hs`][command], [`Next.hs`][advice] |

IO is only in the `Effects/Impl/` folders, in the mains under
`kernel/app/mains/` (`harness-eval`'s reads and writes its files itself, and
`claude-kategory-relay` has its own shell, [`App/Relay/Shell.hs`][relayshell])
and in `App/`, mostly its effect shell, [`App/Shell.hs`][shell] and the modules in
`App/Shell/`. Effects are built on the
[`effectful`](https://hackage.haskell.org/package/effectful) library. An effect
is two files: `Effects/X` is its interface, and `Effects/Impl/X` is its real
code, which only `App/` and tests import. The base ones, such as `Clock`,
`Git` or `Github`, are in [`Shared/Effects/`][effects]. `App/Effects/Log.hs`
is the typed log, over the row effect `Engine/Store/Effects/Log.hs`. Tests run the shell on in-memory
doubles, each in its folder's testlib, such as
[`Shared/Testlib/Doubles/`][doubles]. A few `Workflows/` modules call effects
by their interface. The rest is pure, and Deslop's rules hold that too
([`kernel.yaml`][kernelrules]). The run store is one SQLite file,
`kernel-v2.db`
([ADR 0023](../adr/0023-append-only-event-store-with-rebuilt-projections.md)).

The store has three layers of its own. The same rules hold its imports, and
[`ArchitectureSpec.hs`][archio] that it declares no row type:

```text
Domain  <-  Rows  <-  Effects/Impl
 pure       pure      IO, SQL only
```

- The domain is the events and states the fold decides on: `Run/Event.hs`
  and the `Stored/` types.
- The rows are the database's shape, pure: column codecs
  (`Shared/Stored/Field.hs`), the DDL and row types the tables share
  (`Engine/Store/Table.hs`), each permanent table's row type, DDL and insert
  (such as `Engine/Store/EventRow.hs`), and the mapping between events and
  rows (`Run/Codec.hs`).
- `Engine/Store/Effects/Impl/` runs SQL on rows: `Connection.hs`,
  `Migration.hs`, `Events.hs`. It holds no row type and no mapping.

## The agent compiler

```mermaid
flowchart TD
  src["frontend: roles, profiles, skills, instructions, flows; kernel/"]
  fold["fold the profiles into one checked profile"]
  codegen["backends/claude-code codegen: profile to Claude Code files"]
  link["link: store files into the config dir"]
  load["load: start Claude Code"]
  src --> fold
  fold --> codegen
  codegen --> link
  link --> load
```

The agent config is built like a compiler
([ADR 0011](../adr/0011-agent-compiler.md)). `frontend` is
the vendor-free frontend; each `backends/<vendor>` only translates and
installs.

- **Vendor-free frontend.** Nothing under `frontend` may reach a
  vendor backend, even through another folder; Deslop enforces it
  ([`the-frontend-knows-no-backend`][novendor]). The kernel knows nothing of Claude
  Code either.
- **Claude Code, OpenCode and Antigravity backends.** Antigravity is
  experimental. Codex is planned
  ([COMPARISON](COMPARISON.md#planned-not-built)).
- **Conflicts throw.** Two profiles that set one key to different values are
  an evaluation error, never last-writer-wins (ADR 0011).

### `~/.claude-kategory` isolation

claude-kategory is that backend packaged for anyone with Nix
([`kategory/default.nix`][katdefault]):

| Half | Does |
|---|---|
| Pure | builds the profile's skills, roles and `CLAUDE.md` in the Nix store, every `~/.claude` path rewritten to `~/.claude-kategory` |
| Effect | sets `CLAUDE_CONFIG_DIR` to `~/.claude-kategory`, links the skills and roles, writes `CLAUDE.md`, passes the harness settings with `--settings` ([`link.sh`][linksh]) |

The user's `~/.claude`, `~/.claude.json`, their `settings.json` and login are
never read or written. Install and update: [docs/KATEGORY.md](../KATEGORY.md).

## Roles derived from the step table

```mermaid
flowchart LR
  steps["flows/steps.nix: one row per step"]
  kernelsteps["kernel steps"]
  derive["lib/derive.nix"]
  role["role profile: tools, skills, ops, prose"]
  golden["roles/golden.nix"]
  lock["contexts.lock"]
  steps -->|"steps_match test"| kernelsteps
  steps --> derive
  derive --> role
  role -->|"tools, skills, ops equal"| golden
  role -->|"installed texts equal"| lock
```

No role's tools are written by hand. [`flows/steps.nix`][steps] has one row
per kernel step: its types, outcomes, runner (the lead, or a subagent role)
and the tools, skills, operations and prose it needs.
[`lib/derive.nix`][derive] builds each role's profile from the rows it runs.

| Check | Holds |
|---|---|
| [`steps_match`][stepsmatch] | the table's types and outcomes equal the kernel's steps |
| [sufficient][derive106] | every role holds what each of its steps needs |
| [lean][derive109] | no role holds what none of its steps needs |
| golden | each role's derived capabilities, skills and operations equal [`roles/golden.nix`](../../frontend/roles/golden.nix), so a change shows in review |
| `agent-context` | the texts every agent is given, a role's prose included, equal `apps/agent-context/contexts.lock`, so a change shows in review |
| `claude-delivery`, `opencode-delivery`, `antigravity-delivery` | each client really sends those texts, each as often as expected, with the role's tools; the client's own text equals its record in `records/<flavor>.lock` |

`roles/<name>/role.nix` keeps only a role's identity.

[advise]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Protocol/Advice.hs#L455
[shell]: ../../kernel/app/App/Shell.hs
[relayshell]: ../../kernel/app/mains/relay/App/Relay/Shell.hs
[effects]: ../../kernel/shared/Shared/Effects
[doubles]: ../../kernel/shared/testlib/Shared/Testlib/Doubles
[kernelhooks]: ../../kernel/hooks.nix
[guardshooks]: ../../frontend/hooks/guards/hooks.nix
[kernelrules]: ../../kernel/deslop/rules/kernel.yaml
[archio]: ../../kernel/app/tests/App/ArchitectureSpec.hs
[fuelhs]: ../../kernel/shared/Shared/Stored/Fuel.hs
[authority]: ../../kernel/features/facts/questions/Facts/Questions/Logic/Authority.hs
[evolve]: ../../kernel/features/facts/review/Facts/Review/Logic/Evolve.hs
[hook]: ../../kernel/features/processes/hooks/Processes/Hooks/Logic/Hook.hs
[flowhs]: ../../kernel/engine/Engine/Graph/Flow.hs
[catalog]: ../../kernel/run/Run/Catalog.hs
[block]: ../../kernel/features/flows/blocks/Flows/Blocks/Logic/Block.hs
[combinator]: ../../kernel/engine/Engine/Graph/Combinator.hs
[flows]: ../../kernel/features/flows
[fold]: ../../kernel/run/Run/Fold.hs
[advice]: ../../kernel/app/App/Next.hs
[command]: ../../kernel/app/App/Command.hs
[novendor]: ../../deslop/rules/architecture.yaml
[katdefault]: ../../backends/claude-code/kategory/default.nix
[linksh]: ../../backends/claude-code/kategory/link.sh
[steps]: ../../frontend/flows/steps.nix
[derive]: ../../frontend/lib/derive.nix
[stepsmatch]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/test/State/TableSpec.hs#L38
[derive106]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/lib/derive.nix#L125
[derive109]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/lib/derive.nix#L128
