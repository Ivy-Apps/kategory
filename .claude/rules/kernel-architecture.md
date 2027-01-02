---
paths:
  - "kernel/**"
---

## Kernel architecture

**`kernel/` is a pure core behind a thin `effectful` shell. It is split by
feature, and each feature into layers. A module's name gives its rank, its
feature and its layer: `Facts.Gaps.Logic.Cluster`.**

Design laws and parsing: `agents-kernel.md`. Runners: `haskell.md`.

### Ranks

A module imports its own rank and the ranks below it, highest first here:

| Folder | Modules | Holds |
|---|---|---|
| `app/` | `App.*` | commands, views of the whole run, the effect shell `App.Shell`, one `App.Shell.<Name>` per topic; each executable's `Main` in `mains/<name>/`, the relay's own shell `App.Relay.Shell` beside its `Main` |
| `features/processes/<name>/` | `Processes.<Name>.*` | work over several facts: hand-backs, handover, hooks, steps (the rules a recorded event meets), poster, chief, the autonomous mode, the roadmap's commands, starts and watch; `relay`, which opens the next agent in a new tab of a terminal app; `factory`, which decides what the product's factory opens and ends; `evals`, which judges eval runs and reads of the facts only how a review is written |
| `run/` | `Run.*` | the joined run: event, codec, state, fold, claim, commands, revisions, step catalog and table, roles |
| `features/flows/<name>/` | `Flows.<Name>.*` | flow terms; `blocks` holds the parts flows share |
| `features/facts/<name>/` | `Facts.<Name>.*` | one kind of state each |
| `engine/` | `Engine.*` | the flow core (`Graph`), the plan, run words, the SQLite store |
| `shared/` | `Shared.*` | ids and other saved words, base effects, GitHub, small helpers |

- A fact never imports another fact, not even its `Api`.
- `run` may import a process's `Data/Stored`, nothing else of it.
- A process may use another by its `Api`, never in a loop: handover and
  handbacks, then hooks, autonomous, roadmap-commands and roadmap-watch, then
  chief. It may also read another process's `Data/Stored`, only where the `Api`
  makes a loop or a name clash.
- Outside the fact, only a process's `Data/Stored` may import its
  `Data/Stored`, and a flow its `Data/Stored/Step`.
- Else a feature is entered only by its `Api.hs`, which only re-exports pure
  things. Every feature has one. `app` may also import its `Workflows` and
  `Effects`.
- `Engine/Store` reaches no run word, flow graph or plan, `Upcast` aside. The
  rest of `engine` imports no store.
- An executable but `state`, `state-hook` and `poster` reaches no `Run`.
- `app/checks` is its own library, `app-checks`: `App.Cli` and `App.RulesCheck.*`.
  It imports no other kernel library, so it reaches no run, and Nix builds
  `rules-check` from it without the rest of the kernel.

### Layers

Each layer imports only the ones below it, highest first here:

| Layer | Holds |
|---|---|
| `Workflows/` | use cases with side effects |
| `Effects/` | an effect's interface; its real code in `Effects/Impl/`, which only `app` imports |
| `View/` | text, tables and JSON for a reader; a command's arguments (`Command`), a refusal's words (`Refusal`), the commands a fix names (`FixLines`) |
| `Logic/` | decisions and folds over plain values |
| `Data/Derived/` | types never saved: computed from the log, or plain values no log gives, such as chief's session listing (`LiveSessions`) |
| `Data/Stored/` | types in the log, built from stored types only |

- Only `Workflows`, `Effects` and the `app` modules that run effects know one.
  `pure-code-knows-no-effect` and `io-lives-in-effects-impl` in
  `kernel/deslop/rules/kernel.yaml` name each such module. Add a new one there.
- `Stored` marks a saved type in every rank: `Engine.Run.Stored.Span`,
  `Shared.Stored.Id`.
- A step's type and its codec are one module, `Data/Stored/Step/<Name>`, such
  as `Facts.Planning.Data.Stored.Step.Plan`.
- `Logic/Decide` and `Logic/Evolve` come as a pair, only where the kernel can
  say no because of what was logged, or a later command needs what the event
  changed. `Evolve` never reaches `Decide`.
- `Evolve` holds one pure function per change, on the feature's own state and
  never the whole run: `evolve` takes the state and an event, as in
  `Facts.Gaps.Logic.Evolve`. A fact whose changes are step outcomes has one
  function per change of an outcome, such as `shipped` in
  `Facts.Delivery.Logic.Evolve`, and no `Decide`. `Run.Fold` calls each and
  joins the results.

### Workflow and flow

- A **workflow** is a use case of one feature that runs steps with side
  effects. Example: posting a review,
  `Processes.Poster.Workflows.Posting`.
- A **flow** is a pure graph of steps an agent is led through. Example:
  `Flows.Engineer.Logic.Flow`.

A workflow never holds a flow term, and a flow never calls a workflow.

### What holds it

- **Cabal**: a library's `build-depends`, and no loop between libraries.
- **Deslop**, `deslop check kernel` in `just architecture`: ranks, layers,
  doors and effects, in `kernel/deslop/rules/`. Each rule has a planted fault
  in `faults.yaml`, and each pattern must name a module. No break is excused:
  `kernel/deslop/baseline.yaml` must not exist, so fix the import.
- **hlint**: Prelude's IO, such as `putStrLn` and `readFile`, stays out of
  every module, `app` too, but `Effects/Impl`, `Main`, tests and
  `App.E2E`.
- **`App.ArchitectureSpec`**: the laws the others cannot hold, such as no flow
  reaching who answers a run, or every feature's specs being run.

### Add a feature

1. Pick the rank. It owns one kind of state: a fact. A graph an agent
   follows: a flow. Work over several facts: a process.
2. Put the code in `features/<rank>/<name>/<Rank>/<Name>/`, only the layers it
   needs, with an `Api.hs` for its callers. A process's saved types go in
   `features/processes/<name>/stored/`, their own library
   `processes-<name>-stored`, which `run` imports.
3. Add `library <rank>-<name>` to `kategory.cabal`.
   `kernel/default.nix` reads the libraries from there. Deslop's rules name no
   feature, so they hold the new one as they are.
4. Add its tests, as below.
5. A new event: the steps below.
6. A new command: its feature's `View.Command` parses its arguments,
   `App.Command` lists it, `App.Shell` dispatches it, and the `App.Shell.<Name>`
   of its topic runs it. The events a run command plans: `App.Shell.PlanOf`.

### Add an event

An event belongs to one owner: the engine, a fact or a process. `Run.Event`
wraps each owner's event type in one constructor, such as `OfGap GapEvent`.
`Run.Codec` joins the owners' codecs.

1. Add a constructor to the owner's event type, and its name to the function
   beside it, such as `gapEventType`. A fact has both in `Data/Stored/Event`,
   a process in its `Data/Stored/`, the engine in `Engine.Run.Stored.Event`.
2. Add its writer and its reader to the owner's `Data/Stored/Codec`, the
   engine's to `Engine.Run.Codec`.
3. Add the arms the compiler asks for, in `Run.Fold` and other modules.
4. Add it to the generator in `Run.Testlib.EventGen`.
5. Add its frozen samples (`haskell.md`): `golden/events/<type>/v1.json`, and
   the lines `Run.SnapshotSpec` prints for `golden/event-cases.tsv`.

An owner's first event also needs a constructor in `Run.Event`, and its writer
and readers in `Run.Codec`.

### Tests

Any code folder may have both of these beside its code. Production code
imports neither:

| Folder | Library | Holds |
|---|---|---|
| `testlib/` | `<rank>-<name>-testlib` | `<Rank>.<Name>.Testlib.*`: generators, fixtures, doubles in `Testlib/Doubles/` |
| `tests/` | `<rank>-<name>-tests` | one `<Module>Spec` per module; nothing imports a spec |

- `engine`, `run`, `shared` and `app` do the same with their bare name:
  `run-testlib`, `run-tests`.
- `tests/<Rank><Name>Specs.hs` finds the specs with hspec-discover. Each spec
  is also listed in its Cabal stanza.
- `test-suite <rank>-<name>-test` runs one folder's specs, `unit-test` all of
  them. Add the tests library to `unit-test` too. `test/<suite>/Main.hs` is
  each suite's Main, and `test/` holds nothing else.
- The top `testlib/` holds helpers for every part (`Shared.Testlib.Golden`,
  `Shared.Testlib.TestHook`, `Shared.Testlib.Files`,
  `Shared.Testlib.Concurrently`, `Shared.Testlib.FreePort`). Of the kernel's
  libraries it depends on `kategory:shared` alone.
- A spec that runs the built binaries, git or ctx is
  `e2e/App/E2E/<Name>Spec.hs`, in `state-e2e`.
- `golden/` holds the recorded outputs and the frozen events.

### Cabal

- `build-depends` lists only what the stanza's modules import, another kernel
  library as `kategory:<library>`, never bare. `-Wunused-packages` under
  `-Werror` fails a stanza that lists more. Only `cabal build`
  (`kernel-build`, the test runners) and the Nix checks enforce it: GHCi turns
  the warning off after `:load` (GHC #21110), so the quick runners never
  report it.
- `cabal-version` stays at least 3.4: below it a private sublibrary shadows a
  Hackage package of the same name. `Paths_kategory`, not
  `PackageInfo_kategory`, which needs 3.12.
- Specs sit in libraries, as GHC 9.10 needs one unit per folder for one warm
  quick-test session. `cabal build <suite>` also skips the specs of others.
- Local builds take `-fomit-interface-pragmas` (`cabal.project`): GHC tracks
  an import from another unit by its whole interface hash, so without it a
  body edit at `-O1` recompiles every importer in other libraries. CI and the
  installed `state` are Nix builds and skip it.

### The run store

A run appends its events to one SQLite database,
`$XDG_STATE_HOME/state/kernel-v2.db`. Each event type has its own
`schema_version`, stored beside its payload (`Run.Codec`). `App.Effects.Log` maps
events to rows, `App.Projections` hands each feature's `View.Table` its part of
the run, and only `Engine/Store/Effects/Impl/` speaks SQL.
`state dump <run>` prints the raw rows. The session analyzer
`backends/claude-code/analyze/analyze.py` reads the events, so a format change
updates it too. The step table is `frontend/flows/steps.nix`, handed to
the kernel as JSON (`Run.Table`) and to the roles, whose capabilities and
skills derive from it (`frontend/lib/derive.nix`). Why: ADR 0,
`docs/adr/0000-index.md`.

### Flow terms

A flow is a term of `Flow s i e o` (`Engine.Graph.Flow`), `s` its structure
(`Shape`), built from a small core (`Do`, `Id`, `:>`, `Case`, `Exit`, `Catch`,
`Loop`, `Capped`, `Fork`, `Await`, `Each`, `Scope`, `Handle`), each word with a
law in `App.CategoryLawsSpec`. A named flow composes the blocks of
`Flows.Blocks.Logic.Block`, glued by `Engine.Graph.Combinator` (`choice`,
`choiceLoop`, `skippable`, `parallel`, `upTo`). A flow effect (Pick, Ask,
Await) is an `Eff` with its `Handler`, answered purely in `Run.Fold`. An IO
effect is an `Effects` module, run by `App.Shell.Program`. The words, their laws and
the drawn flows: `docs/harness/FLOWS.md` and
`docs/harness/CATEGORY-THEORY.md`.

How to extend it; the compiler and `parseSteps` name what is missing
(`steps.nix` is `frontend/flows/steps.nix`):

- **A step:** a constructor in its layer's `Stored/Step/` module (its `Sing`,
  `Sig` and `Outcome` cases), its row in `steps.nix`, and its arm in
  `Run.Fold`'s match on `Layer` if its outcome carries data. A step a lead
  records by hand also needs an entry in `recordables` in `App.Record`. A step
  a Fuel may skip goes inside a `skippable`.
- **A step layer:** its module in the `Data/Stored/Step/` of the fact that
  owns it, with its `Raises`, then in `Run.Catalog` a `Layer` constructor, a
  `KnownLayer` instance and an entry in `layers`, then the arms the compiler
  asks for.
- **A branch:** a step whose `Sig` out is a labelled sum, `'( 'PR, 'Nothing,
  'Sum '[ '("done", 'PR), '("skipped", 'PR)])`, its outcomes on
  `'Took "<label>"` legs, then a case after it: `Do Ready :> Case (#done :->
  Id :& #skipped :-> Id :& End)`. The labels are the event names. A branching
  step has no exit and plain summands; `Loop` refuses a sum, so close the
  branches with a `Case` first. The agent's own pick is a `choice`, no step of
  yours.
- **A role that leads a flow:** a `FlowName` constructor in
  `Shared.Stored.FlowName`, its `role` arm in `Run.Role` (name, flow, rung),
  its entry in `leads` of `frontend/flows/default.nix`, and the name in
  a row's `flows` in `steps.nix`. A worker role is only a row's `runner`.
