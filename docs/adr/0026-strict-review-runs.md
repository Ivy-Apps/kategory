# A review run a user starts is strict

## Context

The hook laws leave a lead hatches: `state override`, `state void`, a
hand-recorded spawn and a piped hand-back. A review lead can cut its own
process short through them. A review run the user starts (CI, `/review`,
a dry run) has no caller to catch that. A child review inside an engineer
or architect run has one, and must keep every fallback so a missed hook
never blocks its parent.

```text
state init --flow review|pr-review    principal ByUser  -->  Strict   (hatches closed)
child review of a lead                principal ByRole  -->  Lenient  (every fallback)
```

## Decision

- **Strict is derived, not a flag.** `strictness :: Start -> Strictness`
  ([`Strictness.hs`](../../programs/agents/kernel/run/State/Run/Strictness.hs))
  is `Strict` when the flow is a review (`review` or `pr-review`) and the
  principal is `ByUser`.
  ByRole and ByCaller review runs, and every lead's run, are `Lenient`.
- **A strict run closes four hatches.** `state override`, `state void`, a
  hand-recorded spawn (`<step>.spawned`, `reviewer spawned`) and a piped
  hand-back, the lead's own `FAILED` included. Each is refused as
  `StrictHatch` with a legal fix line.
- **Refusals live in the commands, not the fold.** The CLI refuses a hatch.
  The fold stays permissive, so old logs replay (ADR 0023).
- **A missed hook costs a respawn, never a pipe.** A dead worker's fix line
  says "end your turn". The Stop hook closes the unseen agent as an attempt,
  and `state next` offers the respawn.
- **The spawner starts a strict run's spawns** when its harness gives one
  (`Spawner` in the run's interface, as the opencode plugin does).
  `Spawning` is then `SpawnerSpawns`: the spawner starts exactly the
  spawns `state next --json` lists, and the spawn hook denies the lead's
  own spawn call and any spawn the ready list does not hold. Otherwise the
  lead spawns (`LeadSpawns`).
- **Strict refuses protocol, never free text.** Commands, outcome names,
  line 1 and the hatches are refused in a strict run. The free text of a
  hand-back, such as findings, verdicts and Exposure words, still parses
  totally: a format slip never refuses a finding. A place with a slip,
  `path:12:5` or `path (line 12)`, still gives its line, logged as a repair.
  So does a line that counts `ctx diff`'s `diff` file (`State.Review.DiffLines`).
  One whose line stays unreadable is the whole file, logged as a repair too,
  which a `pr-review` run drops as outside the diff (ADR 0025).
- **Bounded respawn.** A reviewer slot runs 4 attempts (1 + 3 respawns),
  then it is Failed. This holds in every review run. A respawn resumes from
  the earlier attempt's kernel data. In `pr-review` the kernel re-plants
  findings a verifier left unsettled, under a bound; one still unsettled
  after it, if a triage Blocker or Major, makes the verdict `Incomplete`.
- **A continuation is no spawn.** A sent worker that is resumed in place
  (ADR 0025) runs a continued attempt. The cap counts sent workers only,
  and each sent worker is continued at most once.
- **A typed regroup.** `triage.regroup` replaces every `override` fix line
  at triage. At its Fuel cap the run stops as a flow failure.
- **Strict gather.** Planning needs one skeptic hand-back from the `risk`
  loop with facts after line 1: READY, NEEDS_DECISION or BLOCKED.
  Researcher and skeptic share 3 respawns. At the cap the run stops.
- **No hook fallback hint.** A strict run's advice drops the "if a hook
  missed" line.

### Laws

Test paths are under `programs/agents/kernel/`.

| Law | Rule | Test |
|---|---|---|
| No dead ends | every refusal a strict run can hit has a fix line with no hatch | `test/cli/State/Cli/CodeSpec.hs` |
| Hatches | each hatch is refused in a strict run with a legal fix line | `test/cli/State/Cli/Shell/ReviewRunSpec.hs` |
| Lenient children | a child review keeps every hatch | `test/cli/State/Cli/Shell/ChildReviewSpec.hs` |
| Spawner | only a strict run with a `Spawner` interface spawns by the spawner | `test/run/State/Run/StrictnessSpec.hs` |
| Replay | strict rules are command refusals; the fold replays old logs | `test/cli/State/Run/ReplaySpec.hs` |
| Bounded respawn | a slot is spawned at most 4 times, its attempt count never drops and Failed is final | `test/run/State/Run/Work/ReviewerSpec.hs` |
| Continuation | a continued attempt follows a sent one, never another continued one | `test/run/State/Run/Work/ReviewerSpec.hs` |
| Gather | a 4th gather respawn is refused and the run stops; a loop with facts never stops | `ReviewRunSpec.hs` |

## Consequences

- **Departs from ADR 0016**, "best effort, fail open": in a strict run the
  prose names no hand fallback.
- **Departs from ADR 0013**, "a program must not limit the agent": a strict
  run limits the lead on purpose.
- A stopped run exits 3, like a running one. CI resumes it up to its resume
  limit, then the job turns red.
- Child reviews at Max lose 2 attempts per slot: the cap holds in every
  review run.
- Known gaps:
  - Where the lead spawns, a lead that spawns a 5th agent by hand is not
    stopped. The kernel neither advises nor counts it.
  - An agent with no slot stays open after a dead end of the session.

## Considered options

- **A `--strict` flag on `state init`.** Rejected: the flow and the
  principal already say it.
- **Strict for every review run.** Rejected: it breaks "a missed hook never
  blocks" for engineer child reviews.
- **Pipe the dead worker's text.** Rejected: lossy, and the hatch that let a
  lead cut the process.
- **Refuse, or ask, at the regroup cap.** Rejected: refuse loops between two
  refusals, and a headless run has no one to ask.
