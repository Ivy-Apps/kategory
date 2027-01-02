# A run is a pure fold over its event log

## Context

The agent flows are state machines. A run of one must be easy to reason
about, testable as a set of laws, replayable, and never dead weight for the
agent. The kernel (`kernel/`, the `state` program) keeps
each run. [ADR 0018](0018-category-model-haskell-state.md) is the model the
fold walks. [ADR 0023](0023-append-only-event-store-with-rebuilt-projections.md)
is the store that holds the log.

## Decision

```text
state <command> --parse--> event       pure
log ++ [event]  --fold---> run state   pure, or a refusal
run state, facts --advise-> advice     pure
advice          --render--> text       pure
read git and GitHub, append, print     effect shell
```

- **Pure core, effects at the edge.** The functions that decide what a run
  does are pure: no clock, no file, no network. Reading git and GitHub, the
  clock, the store and printing are effects, each an `effectful` effect run
  by the shell. IO is only in the `Effects/Impl` modules and in `app`, where
  `App/Effects/Log.hs` holds the log's effect. Which layer may know an effect
  is [ADR 0032](0032-kernel-ranks-and-layers.md).
- **Algebraic data, total functions.** Events, states and advice are sum
  types. Untrusted text is parsed into them once, at the edge. Every
  function on (state, event) is defined on every pair: a pair with no edge
  is a `Refusal` value, never a throw.
- **Event sourcing.** A run's facts are an append-only log of events in the
  past tense. Its state is never stored: it is rebuilt by replaying the
  log. How the log is stored is ADR 0023.
- **State is a fold.** `replay` (`Run.Fold`) folds a non-empty log
  whose first event is `started`; a log that starts otherwise is refused
  (`NotStarted`). The fold is a partial action of the log on run states: a
  step may be refused.
- **The kernel refuses what its flow lacks.** An event with no edge where
  the run is, a spend past a cap or a ruling the authority table forbids is
  refused: `state` exits 2 and prints `fix: <command>`. The refusal is
  logged as a `Refused` event, so the next `state next`, `state show` and
  hook warn of it. It never moves the run.
- **Some rules hold for a new event only.** They need the log or several facts
  at once, and `Processes.Steps.Logic.Check` checks them before the append.
  The fold takes what most of them refuse, so a stored log still replays.
- **Loops are bounded, but a talk the user drives.** Every other loop is
  bounded between overrides. Every loop holds a capped step
  ([ADR 0020](0020-flow-core-from-sums-and-elgot.md)), and the stuck rule
  stops a loop that meets the same problem two rounds in a row.
- **Override is the escape.** `state override <state> <why>` moves the run
  by hand. It is the one event whose target is not a function of the graph,
  and it is logged like any other. A refusal is never a dead end: the agent
  can override, void a wrong line, or stop the run with a reason.
- **A wrong line is voided, never edited.** `state void <seq> <why>` logs a
  `Voided` event; replay drops both lines, as if neither was logged.
- **Hook records are idempotent.** A hook's record is keyed on a hash of
  the run, the agent, its role and its message (`hookSources` in
  `Processes.Hooks.Logic.Hook`); a span's start on a hash of the run and the tool
  call that spawned it. A hook that fires twice appends once.
- **Outside reads enter as events.** Before it advises, the shell records
  the one outcome the facts or the Fuel already decide (`due` in
  `App.Next`): a draft or ready PR seen on GitHub, the CI of a PR into an
  epic left to the epic's own, a skip the Fuel makes, the present and
  confirm of a plan settled without the user, an architect's adopt. So a replay never reads the world: same log, same
  state.
- **Advice is a function.** `state next` prints what the flow suggests now,
  with its mechanical payload filled in, from the run state and a few facts
  the shell reads (the head commit, the changed lines).
- **Fuel is an event.** The flow's first step records `fuel.set <level>`. A
  rule that depends on it is a pure function of the run state, never a
  branch the agent evaluates.
- **`state show` is the progress view.** No hand-written progress file;
  the PR body is written from the run.
- **Judgment stays in prose.** Which findings to fix, how to slice a task,
  what to ask: the kernel emits the mechanical payload around those
  decisions and leaves the decision to the agent
  ([ADR 0013](0013-deterministic-programs-over-instructions.md)).
- **Laws are tests.** The replay laws and their tests:
  [CATEGORY-THEORY, Log](../harness/CATEGORY-THEORY.md#log) and
  [part, graph and Run(F)](../harness/CATEGORY-THEORY.md#part-graph-and-runf).

## Consequences

- A run is a replayable record. The session analyzer reads its events
  instead of regexing transcripts.
- A refusal costs the agent one `fix:` line, not a stuck run.
- Every rule the kernel adds is a pure function of the log, so it is tested
  without a fake.

## Considered options

- **State in a hand-written progress file.** Rejected: it was missing in 4
  of 8 sampled runs and misnamed in 2 of those 4, and it cannot be
  replayed.
- **A mutable state file the program rewrites.** Rejected: it loses
  history, and a crash mid-write leaves half a state.
- **An advisory machine that never refuses.** Rejected: a log that is no
  path of the flow cannot be reasoned about (law Trace soundness). The
  kernel refuses an event with no edge, logs the refusal, and keeps
  override as the escape.
