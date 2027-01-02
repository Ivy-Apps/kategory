# Guardrails

| Layer, strongest first | What | Can it be skipped? |
|---|---|---|
| CI (per project) | the project's own checks on every PR | no: the engineer flow marks a PR ready only after green CI. A PR into an epic's branch does not wait: the CI of the epic's own PR decides |
| Kernel code | Fuel and caps, the stuck rule, who answers which question | no: `state` refuses the event; `state override` is the one recorded way round |
| Hooks | the run's records, the route gate | best effort: they fail open |
| Guards | secret, read, wait and context guards | best effort: they fail open |

What keeps a run from looping forever, deciding what it should not, or
wasting its context. The vision's principle
[Text first, code once understood](../../frontend/VISION.md#principles)
says when a rule belongs in code. It then sits on the strongest layer that can
hold it: the logic ladder
([ADR 0013](../adr/0013-deterministic-programs-over-instructions.md),
[the reliability pyramid](README.md#the-reliability-pyramid)). The flows:
[FLOWS](FLOWS.md); the loop that applies the rules: [RUN-LOOP](RUN-LOOP.md).

## Fuel and caps

```mermaid
flowchart LR
  spend["a spend past the cap"] --> refused["state refuses it"]
  refused --> kind{"the cap's mode"}
  kind -->|"Refuse"| refuse["advice offers the loop's exits"]
  kind -->|"Stop"| stop["the exits, or state stop rounds"]
  kind -->|"Extend"| extend["a Stuck question: go on? then state record extend"]
```

Fuel is a run's effort level: `low`, `balanced` or `max` (the default), set
by `state record fuel.set <level>` at the run's first step. It decides:

- **Skips**: which optional blocks run (`derisk`, `refine`, `refactor`,
  `polish`). Low runs none of them.
  See [FLOWS: where Fuel skips a step](FLOWS.md#where-fuel-skips-a-step).
- **Review lanes and coverage**: Low seeds house-rules and blockers alone,
  and leaves a reviewer's unread files unread, listed in the review.
- **Caps**: how far each loop may go (below).

A cap is a **meter** on one step: what that step's outcomes spend (each
`pick.loop` one re-review, each `adjust.done` one plan round). Its
**limit** is `up to n` or `one per group` of the plan
([`Limit`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Category/Meter.hs#L54)).
The kernel only counts a `one per group` limit; it refuses nothing there.

The fourteen meter rows, and one cap of the whole run:

| Meter | Step that spends it | Flow | Low | Balanced | Max | At the cap |
|---|---|---|---|---|---|---|
| Researchers | `research` (gather) | engineer, 10x | 1 | 10 | one per fact group | Extend |
| Researchers | `research` (design) | architect | 10 | 60 | 200 | Extend |
| Researchers | `research` (fleet) | fleet | 50 | 200 | 1000 | Extend |
| Interview questions | `interview` | engineer, 10x | 15 | 60 | 200 | Extend |
| Discussion questions | `discuss` | architect | 50 | 200 | 500 | Extend |
| Reviewers | `review_code` | architect | 2 | 10 | 30 | Extend |
| Spawned engineers | `spawn/brief.written` | architect | 1 | 1 | 1 | Extend: one spawned engineer, another at the user's yes; given prompts take no cap |
| Questions | `confirm.questions` | engineer, 10x, architect | 10 | 20 | 50 | Extend |
| Plan rounds | `adjust.done` | engineer, 10x, architect | 5 | 10 | 30 | Stop |
| Re-reviews | `pick.loop` | engineer | 1 | 6 | 8 | Refuse: only `pick.final` is left |
| CI fixes | `fix_pr.done` | engineer | 5 | 5 | 5 | Stop |
| Derisk researchers | `research` (risk) | review | 1, the skeptic alone | 5 | half the open groups | Stop: a review asks no user to go on, as a headless one has none |
| Derisk researchers | `research` (derisk) | engineer, 10x, architect, upgrader | skipped: Low skips derisk | 5 | half the open groups | Extend |
| Regroups | `triage.regroup` | review | 1 | 2 | 3 | Stop: at the cap a stale plan's `triage.done` is refused too, so refusing the regroup would leave no way out |
| Rounds | `merge.next_round` | 10x | 9 | 15 | 50 | Stop: one more round in all than the cap |

The limits sit in the flow terms: [`Block.hs`](../../kernel/features/flows/blocks/Flows/Blocks/Logic/Block.hs),
[`Review/Logic/Flow.hs`](../../kernel/features/flows/review/Flows/Review/Logic/Flow.hs),
[`Tenx/Logic/Flow.hs`](../../kernel/features/flows/tenx/Flows/Tenx/Logic/Flow.hs),
[`Architect/Logic/Flow.hs`](../../kernel/features/flows/architect/Flows/Architect/Logic/Flow.hs) and
[`Chief/Logic/Flow.hs`](../../kernel/features/flows/chief/Flows/Chief/Logic/Flow.hs).

The work graph has caps of its own, per plan and per slice or reviewer, not
per step. A role's Fuel rows hold them too: the engineer's per slice,
the review-lead's per reviewer.

The caps by Fuel:

| Cap | Low | Balanced | Max | Past it |
|---|---|---|---|---|
| Slices per plan | 36 | 48 | 150 | one more add is refused |
| Retries per slice | 1 | 2 | 5 | a new spawn after a failed or stopped worker is refused |
| Successors per slice | 3 | 6 | 20 | a new spawn after an unfinished hand-back is refused |
| Reviewers per plan | 8 | 24 | 80 | a `review_plan.done` planting more slots (reviewer x shard, a house-rules or tests slot reading two shards) is refused, saying how many files fit; replay never refuses an old log |
| Attempts per reviewer | 4 | 4 | 4 | every spawn counts, a respawn while one runs too; once 4 ended with none READY the slot fails and settles as dropped. The advice spawns no 5th; one spawned by hand is not logged |
| Reviewers in flight | 24 | 24 | 24 | the advice spawns no more; a spawn by hand is still recorded |
| Files per shard | 12 | 12 | 12 | a `state shard add` covering more files of the diff, filtered, deferred or deleted ones aside, is refused, and so is a `review_plan.done` with no shard over more, or a shard whose `--port` is neither in the checkout nor deleted by the diff; replay never refuses an old log |
| Requirement groups | 1 | 1 per 5 requirements, at most 4 | 1 per 5 requirements | a `review_plan.done` with more groups is refused, naming the live count; `state next` at `review_plan` prints the cap |
| Gather respawns per review | 3 | 3 | 3 | a researcher or skeptic spawned after another of its loop handed back no READY with facts after line 1 is a respawn, one count over the risk loop; a loop's first researchers are none. Past 3 a respawn's `research` pick is refused, and once a loop's researchers all ended with no facts `state next` offers only `state stop rounds <why>`. A loop with a researcher that has facts never stops. Counted from the log |

They sit in each kind of work:
[`Task.hs`](../../kernel/features/facts/workgraph/Facts/Workgraph/Logic/Task.hs),
[`Slice.hs`](../../kernel/features/facts/workgraph/Facts/Workgraph/Logic/Slice.hs),
[`Evolve.hs`](../../kernel/features/facts/review/Facts/Review/Logic/Evolve.hs) for reviewers and
[`Verifiers.hs`](../../kernel/features/facts/review/Facts/Review/Logic/Verifiers.hs). The
groups cap is in [`Grouping.hs`](../../kernel/features/facts/requirements/Facts/Requirements/Logic/Grouping.hs).

A roadmap item has a cap on its starts, the same at every Fuel: 3. A start
counts once its run is over and it never had a finished PR. A session that died
before it opened a run does not count. At the cap the item is parked, so
`chief start item` refuses it. No override or `extend` lifts that: only
`chief roadmap retry <item> --changed "<what>"` does, and each one allows one
more such start. The cap is in
[`Standing.hs`](../../kernel/features/facts/roadmap/Facts/Roadmap/Logic/Standing.hs).

Every cap the kernel counts, but the in-flight one, refuses the spend past
it, whatever its mode
([`spend`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Fold.hs#L1285)).
Every loop but a talk the user drives is bounded between overrides: an
override out of a loop, or the user's yes to more, grants a fresh budget.
The mode ([`AtCap`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Category/Meter.hs#L72))
only picks what the advice offers at the used-up step
([`capRecords`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Protocol/Record.hs#L157)):

| Mode | Offers | Used where | Why |
|---|---|---|---|
| Refuse | the loop's exits | re-reviews | a review loop has a safe exit: `pick.final` |
| Stop | the exits, or `state stop rounds <why>` | plan rounds, CI fixes, 10x rounds, regroups, a review's research | going on without a person would waste work. The stop freezes the run; `state init --resume <run> --reopen "<why>"` takes it on where it stopped |
| Extend | `state record extend <why>`, after a `Stuck` question "go on?" | researchers, questions | more may be fine, but the user decides |

An `extend` grants again every extendable meter that holds the run
([`extended`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Fold.hs#L1266)).

A higher Fuel never allows less than a lower one
([`limitAtMost`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Category/Meter.hs#L58),
[`skipsAtMost`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Category/Fuel.hs#L84); the law is in
[CATEGORY-THEORY](CATEGORY-THEORY.md#laws-and-tests)).

### One source for Fuel

- The kernel is the one source: each cap and skip is a `PerFuel` value in
  the flow term
  ([`Fuel.hs`](../../kernel/shared/Shared/Stored/Fuel.hs)).
- A role's Fuel rows are its steps that vary by Fuel. A cap equal at every
  Fuel, such as CI fixes, is not in them.
- Each role reads only its own rows. A lead its own run starts (engineer,
  10x, architect, upgrader, fleet) reads them from `state next` and `state resume`,
  at its run's Fuel alone. A worker's file pastes its rows from
  `state render fuel --role <role>`, a column per level: it may run with no
  run of its own. A Nix check fails when a pasted block differs from the
  render, or a lead's file holds a table
  ([`rendered.nix`](../../kernel/rendered.nix)).
- No skill, role or instruction may repeat a Fuel row: the
  [`modes`](../../frontend/lib/passes/modes.nix) pass fails the build.

### One owner per rule

- Each rule lives in one file, found by its fingerprint phrases: the
  [`owned`](../../frontend/lib/passes/owned.nix) pass fails the build
  when a phrase shows up in another skill, role, instruction or profile file.
- A rule with no owner bans its phrases, kernel code included: `delegated`
  (#360's law Principal-blind).
- Restatements a later task rewrites sit on an allowlist with that task's id.
  An entry whose phrase left its file fails too, so each task drops its own.
- The harness's terms live in one
  [`glossary`](../../frontend/instructions/topics/glossary.md); its
  pass fails when a seed term has no entry.

## The stuck rule

```text
rounds {A, B} then {B, C}   B is in both: stuck
rounds {A, B} then {C, D}   nothing shared: not stuck
```

A cap ends a loop late. The stuck rule ends it early, when the loop makes no
progress. It is kernel code, not a hook
([`stuck`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Fold.hs#L1797)).

- Each round of a loop (review, CI) finds **problems**: review rows, unmet
  requirements, failing checks ([`Problem`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Fold.hs#L366)).
- A loop is **stuck** when its last two rounds, in a row, share a problem.
- The advice then is to ask a `Stuck` question. Once it is asked, the
  loop's exits open from where the run is: a stuck review loop may end with
  `pick.final` at `fix` ([`stuckExits`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Fold.hs#L1773)). A
  CI loop never claims CI is green.
- Only the last two rounds count, on purpose: a loop that alternates
  (A, B, A, B) is not caught; its cap ends it.

## Who answers which question

| Kind | Worker | Lead | Review lead | Orchestrator | User |
|---|---|---|---|---|---|
| Fact | forwards | answers | answers | answers | never asked |
| Pick | forwards | answers | answers | answers | answers |
| Design | forwards | answers if its plan or brief settles it, in a child run | answers | answers if it passes the rule test | answers |
| Scope | forwards | answers if its plan or brief settles it, in a child run | answers | answers if it passes the rule test | answers |
| Confirm | forwards | forwards | answers | answers if the task plan fits the confirmed breakdown | answers |
| Security | forwards | forwards | answers | answers if the user already answered it, or it is obvious | answers |
| Stuck | forwards | forwards | answers | answers if no retry was spent on it yet | answers |

A question's **kind**, and the rung of the asking run, decide who may answer
it. The rungs: workers (subagents), leads (engineer, architect), the review
lead (a `review` run's review-lead), the orchestrator (10x), the user
([`Rung`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Role.hs#L85)).
The table is
[`authority`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Ask.hs#L131).
The rule test: the answer is lower-impact, mostly obvious and reversible
([`Cond`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Ask.hs#L109)).

A lead's plan or brief settles a question when the answer already stands in it.
The plan must be confirmed. This counts only in a child run: one with a parent
run above it. The parent reads the ruling and its basis in the hand-back
([`Cond`](../../kernel/features/facts/questions/Facts/Questions/Data/Derived/Routing.hs)).

The review lead answers every kind because a review runs headless in CI
([ADR 0025](../adr/0025-review-shards-on-the-work-graph.md)).

A question climbs until a rung may answer it:

```mermaid
sequenceDiagram
  participant W as Worker
  participant E as Engineer run
  participant X as 10x run
  participant U as User
  W->>E: hand-back NEEDS_DECISION Design
  E->>E: state ask --kind Design --from <worker>
  alt its plan or brief settles it
    E->>E: state rule <qid> ... --basis <event-id>
    E-->>X: the hand-back shows the ruling and its basis
  else it does not
    E->>X: state forward <qid>
    X->>X: rule test passes? then state rule
    opt it does not pass
      X->>U: ASK Design ...
      U-->>X: answer
    end
    X-->>E: the answer comes down, the engineer resumes
  end
```

The model judges the conditions ("is this obvious?"); no code can. The
kernel checks the structure ([`Triage.hs`](../../kernel/features/facts/questions/Facts/Questions/Logic/Triage.hs)):

- A ruling where the row says forward, or never asked, is refused.
- A forward is refused only for a `Fact` below the user, or for any
  question at the review lead or the user, who forward to no one
  ([`forwardAnswered`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Ask.hs#L290)).
  So a lead may forward a `Pick` that needs the user.
- A `Security` ruling needs a basis: an earlier event or `obvious:<why>`.
- A lead's `Design` or `Scope` ruling in a child run needs one too: the event that
  settles it. `obvious:<why>` and the question's own id are refused. Whether that
  event settles the question is the model's judgment.
- An outcome that would finish the run is refused while a question waits for the
  run's triage. A forwarded or parked question does not block it. `state stop`
  still ends the run.
- A question is never re-tagged away from `Security`
  ([`raise`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Ask.hs#L161)).

A forwarded question goes to whoever started the run: the user, the parent
run, or the agent that spawned this one
([`deliver`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Ask.hs#L427)). The model of these handlers is in
[ADR 0020](../adr/0020-flow-core-from-sums-and-elgot.md) and [CATEGORY-THEORY](CATEGORY-THEORY.md).

## Hooks

Ten state hooks, each `state-hook <name>`
([`kernel/hooks.nix`](../../kernel/hooks.nix),
[`Hook.hs`](../../kernel/features/processes/hooks/Processes/Hooks/Logic/Hook.hs)):

| Hook | Event | Does | Kernel function | Kind |
|---|---|---|---|---|
| `state-resume` | session start | records `session_started` (harness, transcript, launch dir, source, model), and `Restarted` if agents were lost; prints `state show` and `state next`, or in its place the page of a takeover still due; after a compaction it names `state resume` | `sessionOf`, `restartOf` | best effort |
| `state-spawn` | before a spawn | at a choice, records the spawn, which opens a child (a researcher's `spawned`), after the one pick into it when the run is back at the gather. An implementer's or reviewer's spawn is sent to its slice or reviewer. A spawn whose child is a run (a review-lead, an engineer, a delegate) opens only a telemetry span: the child's own `state init --parent` records the child. It prints the line it recorded and a warning if the spawn is off the advice. It runs after the guards: a spawn one of them denied (`denied`) logs nothing, no span and no step, only the run's own refusal if any | `spawnedAt`, `offAdvice` | best effort, denies |
| `state-handback` | before a hand-back | records the worker's hand-back. A child run's recorded hand-back settles its parent's await. The child run's lead's own hand-back hook ends the telemetry span its spawn opened. A worker's hand-back whose line 1 opens with no token is **denied** once per agent, telling the worker to call again with a token; its retry goes through | `handbackPlan`, `handbackVerdict` | best effort, denies once |
| `state-bind` | after a shell or a spawn | binds the agent to its run after `state init` in this store, and a spawned worker not yet bound by its prompt at its start; records `session_started` (trigger `init`) when no session bound the run yet, another one bound it last, or another agent of the same session did and the run was handed over since | `bindOf` | best effort |
| `state-route` | before a shell, edit, write or spawn | **denies** the calls listed below | `parentlessInit`, `ownChildInit`, `chiefOnly`, `route`, `gate` | deny |
| `state-begin-*` | an agent starts, a skill is typed or called | binds a starting worker to the open span whose brief is its prompt and tells the agent how its work begins | `beginText` | best effort |
| `state-stop`, `state-stop-call` | an agent stops, or a lead stops one | records a child run whose agent ended with no hand-back, and a slice's implementer that stopped | `agentsEnded` | best effort |
| `state-sent` | after a message to an agent or a session | records in chief's run a message chief itself sent to a session, with its text, unless `chief tell` or `chief answer` logged that message in the last 15 minutes. It logs only a send the session took, never a subagent's, and tells the agent nothing | `sendOf`, `isSendOf` | best effort |
| `state-context` | after every tool | records a lead's context crossing its warn limit and its hard stop (`AGENT_CONTEXT_LIMITS`, [the limits](#guards); chief has its own): from the warn limit its run drains for a self-resume; at the hard stop the lead is told again to hand over and relay. Under a `state` call, and at a crossing before its notice, the lead sees `context 189k · handover 300k · room 111k` below its warn limit and `context 310k · draining · hard stop 600k` at or past it | `crossings` | best effort |
| `state-messages`, `state-messages-stop`, `state-messages-end` | before every tool, at a stop, at a session's end | saves each message you typed to a run's lead in the run's log as `user_message`, once and word for word, but not its goal or a bare `resume` line. Before a tool it starts only when a message is new. It tells the agent nothing. A client that sends no messages (OpenCode) logs none | `unsaved` | best effort |
| `state-denied` | after a guard or auto mode blocked a call | logs one `tool_denied` per blocker: the agent, the tool, a shell call's full command, the blocker and its reason. It goes in the agent's own run, else in the run its session's lead is bound to, a run that is over too. With neither, nothing is logged. It skips a denial the kernel's own hook logged already, as `handback_refused` or `spawn_refused`. It tells the agent nothing | `denialRun` | best effort |

Three state hooks deny
([ADR 0016](../adr/0016-hooks-drive-the-state-record.md)). `state-route`
([`Route.hs`](../../kernel/app/App/Route.hs)) denies:

- a subagent's `state init` with no `--parent`;
- a root session's `state init --parent` naming the run it is bound to: the
  init would bind the session to the child, whose handover starts no
  successor for the parent. The session spawns the child's role with that
  line instead. A subagent's own such init and any `state init --resume`
  pass;
- a subagent's `chief` or `state chief`, or its `state answer` by a code or
  with `--said`, which relays the user's words, or `--quote`, which gives
  chief's own answer on proof. Behind `timeout 30` and the
  like too. A `chief` call that asks for help passes: `--help` or `-h` is its
  last word, no word before it starts with a dash, and no `xargs` runs it. It stops mistakes only: `sh -c`, `env chief`, `then chief`, a
  substitution, a script file and a crashed hook let it pass;
- a `state` call aimed at another run than the agent's own or its child's;
- a `state` call of a session whose run another session's `state init` took
  over since, with a `fix:` line that says to stop;
- a lead's edit, write, spawn, `git commit`, `git push`, `gh pr create` or
  `gh pr merge` before its `state init`.
- a lead's spawn but a researcher's in handover mode, from its context
  warn limit until its session ends or the run is taken over in that
  session, and a spawn of a child lead (an
  engineer) while 10 are at work (`Processes.Handover.Logic.Relay`). Chief's
  handover mode denies a spawn only after its handover.

Hooks keep the run's record in step with what the agents do, so the model
need not remember to record it
([ADR 0016](../adr/0016-hooks-drive-the-state-record.md)). Every record a
hook writes is idempotent: a hook that fires twice records once (see
[RUN-LOOP](RUN-LOOP.md#the-run-store)). One exception: a blocked call that
names no call id is logged each time its hook fires.

`state-denied` has a limit: a call that a deny rule in the settings blocks, or
that the person answers "no" at a prompt, is not logged. Claude Code sends no
`PermissionDenied` for either.

A missed hook never blocks a lenient run, any run but a review the user
started. Each record a hook writes has a lead command that writes the same
event, and hook plus lead append it once:

- `state slice spawned|stopped` and `state handback implementer --slice <id>`;
- `state reviewer spawned` and `state handback reviewer --reviewer <id>`;
- `state handback review-lead --child <run>`, a no-op once the child run
  is finished.

A strict run, a review the user started, refuses these lead commands for
its workers: its hooks alone record them
([ADR 0026](../adr/0026-strict-review-runs.md)).

## Guards

| Guard | When | Denies |
|---|---|---|
| [secret](../../frontend/hooks/guards/secret-guard/secret-guard.py) | before a shell call, on a host with secret files | a command that names a secret file or its directory, expands a secret variable, or runs `printenv`/`env` inside a substitution |
| [read](../../frontend/hooks/guards/read-guard/read-guard.py) | before a shell call or a read | `cat` or `git show` over the read limit to the screen, or a read with no limit of a text file over it, where a read from an offset counts only its tail; skills, instruction files and `.claude/rules/` files are exempt |
| [wait](../../frontend/hooks/guards/wait-guard/wait-guard.py) | before a shell or delegate call | a foreground sleep of 10 s or more, a sleep loop, `tail -f`; in a subagent also CI watches, a status read repeated word for word, a status read in a loop and a spawn whose `run_in_background` is not `false`. A `for` over a list passes when the read names its variable and no loop in the command sleeps. A `--help` or `-h` call and a `command -v` lookup read no CI. In a role that may edit or names no role, also a bare full `nix run .#kernel-test` or `just kernel test` with no pattern, backgrounded or not: the hint names `kernel-quick-test` with a pattern |
| [context](../../frontend/hooks/guards/context-guard/context-guard.py) | after every tool | nothing: it only tells the agent its context size |

Guards stop common accidents before a tool runs
([`guards/hooks.nix`](../../frontend/hooks/guards/hooks.nix)).
When several deny, each reason is told, in the order above.

The limits (the read limit, the check hand-back size, the long-check
minutes) live once in
[`limits.nix`](../../frontend/hooks/guards/limits.nix). The scripts get
them as placeholders, and the [`owned`](../../frontend/lib/passes/owned.nix)
pass fails the build when `checks.md` or `engineering.md` stops naming them.

The context guard speaks at the warn limit, at the stop limit, then every
10k tokens past it. A `researcher` or a `skeptic` also sees one line at each
other new 20k step: its size, its report limit and the room left. The limits are
[`hooks/context.json`](../../frontend/hooks/context.json), which
`state-context` reads too. `AGENT_CONTEXT_LIMITS` in the session's
environment names another file of that shape for both, such as a
test-sized one for a probe.

The table's `flows` map gives a top-level session the limits of its run's
flow: `fleet`, chief's, has a row. A flow it does not name gets `main`, and
a subagent never takes a flow's row. Only `state-context` reads `flows`. The
guard cannot see the run, so it speaks to chief at `main`'s limits.

A `state` lead (the top-level session or an `engineer`) enters handover
mode at its warn limit: it spawns what is already recorded as owed, then
nothing new but a researcher, lets the agents at work hand back, then runs
`state note --tier core|useful|archive` and
`state handover --reason context`, the last line of the list it prints first,
and each `fix:` line a refused handover prints. Handover mode may run past
the warn limit. The top-level lead then ends its session as `state next` says:
its line starts a successor session that takes the run on. If none starts, it
asks the user to run `/<role> resume <run>` in a fresh session
([RUN-LOOP](RUN-LOOP.md#resume-after-a-crash-or-a-lost-context)). An
`engineer` hands back, and its caller resumes its run.

Chief's drain holds nothing back. `state next` keeps every option and adds
how to hand over. The kernel tells chief to start no new subagent but a
`second-opinion`, and refuses none it allows before the drain. Only the
handover itself waits: while a helper of chief's other than a
`second-opinion` is at work, `state handover --reason context` is refused at
any size.

The top-level lead's stop lies far past its warn limit (the table below): a
whole drain grew a lead's context by about 50k (2.4k tokens per wake). It
is never a dead stop: past it the guard and `state-context` tell the lead
again to hand over and run the launcher `state next` names.

A `researcher` or a `skeptic` has nothing to commit. At the warn limit, its
report limit, it is told to finish the thought, write its notes and hand back,
with each open question and where to go on. The same text comes again at the
stop and past it. Its lead can send a fresh researcher.

Everyone else is told at the warn limit to never run a long check itself,
with the minutes from `limits.nix`, and the top-level session with no
`state` run to note what remains. Past the stop, a subagent commits, pushes and hands back a short
note, so a fresh agent continues from the log; a session with no run
writes a short note to its notes dir and tells the user how to resume.

| Who | Warn | Stop |
|---|---|---|
| top-level session | 300k | 600k |
| chief, the top-level session of a `fleet` run | 180k | 600k |
| engineer subagent | 260k | 350k |
| implementer subagent | 120k | 160k |
| researcher and skeptic subagents | 160k | 300k |
| any other role | 220k | 300k |

## Hooks fail open; they are not a security boundary

- **Fail open.** A guard that cannot read its input prints nothing and allows
  the call. A hook that crashes or prints something invalid never blocks: the
  dispatcher turns its error into context for the agent
  ([`run_hook`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/hooks/agent_hook.py#L327)). When several hooks answer, a
  deny wins and their contexts join
  ([`combine_verdicts`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/hooks/agent_hook.py#L265)).
- **Best effort.** A hook works only when the client fires it. So no skill
  assumes a hook fired: the prose names the fallback (`state record
  <step>.spawned`, `state handback <role>`).
- **Not a security boundary.** The guards read command text, and a
  determined command can always get past text matching (a script can read a
  file a `cat` could not). They catch careless commands and tell the model
  why. The boundaries are elsewhere: the client's permission deny rules, and
  secrets that reach a session only as file paths.

What is enforced for certain lives in the kernel: an event off the flow's
graph, past a cap, or a ruling the authority table forbids is refused no
matter what the model or a hook did. The one exception is `state override
<state> <why>`: it moves the run by hand, and the log keeps the why.

## CI on top

CI is the top of [the reliability pyramid](README.md#the-reliability-pyramid):
each project's own gate, outside the harness. In this repo,
[`check.yml`](../../.github/workflows/check.yml) runs on every PR: lint,
`deslop` architecture rules, format and each flake check once, on
x86_64-linux. Main builds them on aarch64-linux too. Its `guards` job fails
when a frozen event sample changed or was deleted, and prints a notice when an
architecture rule, its planted fault or a check changed.
The flake checks hold `agents-check`, which runs the passes above (Fuel
rows, rendered blocks, hooks, roles, flows). An engineer run waits for CI
in its `ship` block and fixes red CI up to 5 times, unless its PR goes into
an epic's branch: then the CI of the epic's own PR decides.
