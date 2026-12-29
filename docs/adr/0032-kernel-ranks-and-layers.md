# The kernel is split by feature into ranks, and each feature into layers

## Context

The kernel keeps many kinds of state: gaps, reviews, plans, questions and
more. Split by technical layer alone, one change crosses every folder, and
nothing says which code owns a kind of state. Split by feature alone,
features reach into each other until none can change on its own.

Two things must also be easy to see. One is which types are in the log, as
old rows meet new code ([ADR 0023](0023-append-only-event-store-with-rebuilt-projections.md)).
The other is which code may touch the world, as a run is a pure fold
([ADR 0014](0014-pure-core-event-sourced-flow.md)).

## Decision

**A module's name gives its rank, its feature and its layer:
`Facts.Gaps.Logic.Cluster`.** Imports go down the ranks, and down the layers
inside a feature. The working detail, and how to add a feature, is in
[`.claude/rules/kernel-architecture.md`](../../.claude/rules/kernel-architecture.md).

### Ranks

A module imports its own rank and the ranks below it, highest first here:

| Rank | Is for | Why it is apart |
|---|---|---|
| `app` | the commands, the views of a whole run, the effect shell, the executables | the one place that joins everything and picks each effect's real code |
| `features/processes` | work over several facts, such as a hand-back or a chief's merge | a rule over several facts gets an owner, and no fact grows to hold it |
| `run` | the joined run: its event, codec, state, fold and step catalog | a run is one log of every owner's events, so one place joins them |
| `features/flows` | the graphs an agent is led through | a flow is a plan: it never knows a run or who answers it |
| `features/facts` | one kind of state each, such as gaps or reviews | each kind of state has one owner |
| `engine` | the flow core, the plan of work, run words, the SQLite store | it would serve any flow, so it names no feature |
| `shared` | ids and other saved words, base effects, GitHub, small helpers | every rank needs them |

- **A fact imports no other fact**, not even its `Api`. A caller passes the
  value in, or a process joins the two.
- **A flow uses facts and other flows by their `Api`.** It may also import a
  fact's saved steps, `Data/Stored/Step`, as it is built from them. `blocks`
  holds the parts that flows share.
- **`run` sits between flows and processes.** Processes read the joined
  state. `run` reads only what they save, so a process's saved types are a
  library of their own, `processes-<name>-stored`. This keeps the libraries
  free of a loop.
- **A process may use another by its `Api`, never in a loop.** It may also
  read another process's `Data/Stored`, where going through the `Api` would
  close a loop or bring two things of one name.
- **A feature has one door, its `Api`.** It only re-exports pure things of its
  own feature. `app` may also import a feature's `Workflows` and `Effects`.
  Apart from a flow's steps, only a process's `Data/Stored` may import a
  fact's `Data/Stored`, as a saved type is built from saved types only.
- **The engine's store stands alone.** It keeps rows and reaches no run word,
  flow graph or plan. Only `Upcast` reads an event's name with the flow core.
  The rest of the engine imports no store.
- **A command that only reads a repository reaches no run.** Of the
  executables, only `state`, `state-hook` and `poster` work on a run.

### Layers in a feature

A feature has only the layers it needs. Highest first:

| Layer | Is for | May import, in its feature |
|---|---|---|
| `Api` | the door for other features | any layer, pure things only |
| `Workflows` | use cases with side effects, such as posting a review | `Effects`, the interfaces only, and the pure layers |
| `Effects` | an effect's interface | the pure layers |
| `Effects/Impl` | the effect's real code, the only raw IO outside `app` | its interface and the pure layers |
| `View` | text, tables and JSON for a reader | `Logic`, `Data` |
| `Logic` | decisions and folds over plain values | `Data` |
| `Data/Derived` | types never saved: computed from the log, or plain values no log gives | `Data` |
| `Data/Stored` | types in the log, and their codec | stored types only |

- **Saved is visible.** A type under `Stored` is in old logs, so a change to
  its shape must still read them. In a feature, a type elsewhere is free to
  change. `engine` and `shared` mark saved types the same way:
  `Engine.Run.Stored.Span`, `Shared.Stored.Id`. The store's own row type,
  `EventRow` in `Engine/Store/`, has no such mark.
- **Effects stay at the edge.** Only `Workflows`, `Effects` and the `app`
  modules that Deslop's rules name know an effect. The rest of `app` is pure.
  Only `app` picks an `Impl`, so everything else runs in a test without the
  world.
- **A workflow is not a flow.** A workflow is run by the kernel and has side
  effects. A flow is a pure graph an agent follows, a term in
  `Logic/Flow`. Neither holds the other.

### Test code

It sits beside the code it tests, in two folders and two libraries.
Production code imports neither.

- `testlib/` holds generators, fixtures and doubles that other parts reuse.
  An effect's double is in its owner's `Testlib/Doubles/`.
- `tests/` holds the specs. Nothing imports a spec.

`engine`, `run`, `shared` and `app` have both folders too.

### What enforces it

Each rule is held by the tool that can see it:

| Tool | Holds |
|---|---|
| Cabal, one library per feature | what a library may import at all, and no loop between libraries |
| Deslop, `kernel/deslop/rules/` | ranks, the one door, layers, saved types, effects, the store, test code |
| hlint, `.hlint.yaml` | Prelude's IO, which needs no import, in `app` too |
| `App.ArchitectureSpec` | what the others cannot see: every feature's specs run, no flow reaches `Principal`, no file names a principal mode, the store declares no row type |

How Deslop runs and its planted faults are in
[ADR 0008](0008-deslop-enforces-the-architecture.md).

## Consequences

- A change to one kind of state stays in one folder, with its tests, its
  codec and its words.
- A wrong import fails the build or CI, and Deslop's message names the fix.
- Paths are long and repeat the name:
  `features/facts/gaps/Facts/Gaps/Logic/Cluster.hs`. Deslop reads module
  names and not folders, so the rank must be in the name.
- `kategory.cabal` has many small libraries. A new feature adds its own.
- No break is accepted. A spec that needs a higher rank lives in that rank.
- No rule limits the size of `app` or of a process. A review must watch it.

## Considered options

- **Layers as the top folders.** Rejected: one change to one kind of state
  crosses many folders.
- **Features that never import each other.** Rejected: `app` would carry every
  join.
- **The joined run in `app`.** Rejected: processes read it, so the libraries
  would form a loop.
- **Rules over several facts in `run` or in the flow blocks.** Rejected: `run`
  would mix rules into the join, and a flow cannot see the state.
