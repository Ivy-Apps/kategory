# Flows

Which skill to run: [README, Where to start](README.md#where-to-start).
This page draws each flow: [Engineer](#engineer), [10x](#10x),
[Architect](#architect), [Upgrader](#upgrader), [Fleet](#fleet),
[Review](#review) and [PR review](#pr-review).

A flow is the path one run walks: a state machine. Its states are steps
(plan, implement, review, ...); its arrows are the outcomes a step can end
in.

The diagrams are not drawn by hand. Each is the output of
`state render mermaid --flow <flow>`, and a Nix check fails when the page and
the kernel disagree ([Keeping this page true](#keeping-this-page-true)).

Three kinds of state stand out. Every other state keeps the plain look.

| Look | Meaning | Examples |
|---|---|---|
| Blue fill, blue border | Scheduler: a fork or await that starts the ready items of a work graph as their dependencies finish | implementer slices (`implementers`), fix slices (`fixers`), reviewers (`review_agents`) |
| Dashed purple border | Sub-flow: a fork or await whose workers are child runs, each a whole flow | review under engineer (`review`), delegates (`delegates`) |
| Blue fill, dashed purple border | Both: a scheduler whose workers are child runs | 10x tasks, each an engineer run (`engineers`) |
| Amber fill | Join: the kernel passes it by itself once its await is done | `implement`, `judged` |

## Engineer

The recommended flow for one task. From a task to a ready pull request:

1. Set the Fuel. It decides which optional blocks run
   ([Fuel skips](#where-fuel-skips-a-step)): Low runs none of them.
2. **Agree** on a plan: gather facts, interview the user, derisk, plan,
   refine, present, confirm. Derisk is a second research loop: a skeptic
   runs a pre-mortem on the notes, researchers answer what it opens, then
   a short interview. Refine runs simplify, generalize, standards and
   align passes on the plan.
3. **Build**: draft PR, slice, implement, refactor. At `slice` the lead
   draws the plan as a graph of slices (`state slice add|change|drop`, at
   any step). One implementer starts per ready slice, in its own worktree,
   once the slices it waits on are merged. `implement` passes by itself
   once every live slice is merged or dropped. Then refactor polishes the
   diff. Unasked scope is for code and sensitive engineer reviews to
   catch.
4. **Review**: one child review run, led by a review-lead. It judges each
   requirement (`R1`, `R2`, ...) the lead recorded at confirm. If it finds
   rows: pick, fix, re-review, in a loop. The pick splits its findings into fix
   slices, one fixer each, run and merged as Build's slices are.
   `pick.final` is refused while a requirement is not met and a re-review
   is left.
5. **Describe** the PR: describe, add visuals, simplify the text.
6. **Ship**: wait for CI, fix it, mark the PR ready. A PR into an epic's
   branch does not wait: `state next` records `await_ci.deferred` by
   itself, and the CI of the epic's own PR decides. The base is the one
   GitHub shows, else the one `draft.done` logged.
7. **Gaps**: the lead logs the gaps the run hit but never logged, and
   fixes each gap's source (`harness`, `code` or `setup`). It marks
   `fixed` the gaps its brief names that a PR of the run fixes, and fixes
   or closes no other.

Source: [`Engineer.hs`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Flow/Role/Engineer.hs#L21),
built from the blocks in [`Block.hs`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Flow/Block.hs#L64).

```mermaid

stateDiagram-v2
  direction TB
  state "gather/researchers" as gather__researchers
  state "gather/notes" as gather__notes
  state "gather/research" as gather__research
  state "derisk/researchers" as derisk__researchers
  state "derisk/notes" as derisk__notes
  state "derisk/derisk_research" as derisk__derisk_research
  [*] --> fuel
  fuel --> gather: set
  gather --> gather__researchers: enough
  gather --> interview: interview
  gather --> gather__research: research
  gather__researchers --> gather__notes: done
  gather__researchers --> gather__researchers: handed_back
  gather__notes --> skip_derisk: done
  gather__research --> gather: spawned
  interview --> gather: asked
  skip_derisk --> derisk: run
  skip_derisk --> plan: skip
  derisk --> derisk__researchers: enough
  derisk --> derisk_interview: interview
  derisk --> derisk__derisk_research: research
  derisk__researchers --> derisk__notes: done
  derisk__researchers --> derisk__researchers: handed_back
  derisk__notes --> plan: done
  derisk__derisk_research --> derisk: spawned
  derisk_interview --> derisk: asked
  plan --> skip_refine: done
  skip_refine --> simplify_plan: run
  skip_refine --> present: skip
  simplify_plan --> generalize_plan: done
  generalize_plan --> standards_plan: done
  standards_plan --> align_plan: done
  align_plan --> present: done
  present --> confirm: done
  confirm --> adjust: adjusted
  confirm --> draft: confirmed
  confirm --> present: questions
  adjust --> gather: done
  draft --> slice: done
  slice --> implement_slice: done
  implement_slice --> implementers: each_done
  implement_slice --> implement_slice: spawned
  implementers --> implement: done
  implementers --> implementers: handed_back
  implement --> skip_refactor: done
  skip_refactor --> refactor: run
  skip_refactor --> spawn_review: skip
  refactor --> spawn_review: done
  spawn_review --> review: spawned
  review --> judged: done
  review --> review: handed_back
  judged --> pick: done
  pick --> describe: final
  pick --> fix_slice: loop
  fix_slice --> fixers: each_done
  fix_slice --> fix_slice: spawned
  fixers --> fix: done
  fixers --> fixers: handed_back
  fix --> re_review: done
  re_review --> describe: clean
  re_review --> pick: rows
  describe --> skip_polish: done
  skip_polish --> visual: run
  skip_polish --> await_ci: skip
  visual --> simplify_pr: done
  simplify_pr --> await_ci: done
  await_ci --> ready: deferred
  await_ci --> ready: green
  await_ci --> fix_pr: red
  fix_pr --> await_ci: done
  ready --> gaps: done
  ready --> gaps: skipped
  gaps --> [*]: done
  classDef scheduler fill:#dbeafe,stroke:#2563eb,stroke-width:2px,color:#1e3a8a
  classDef subflow stroke:#9333ea,stroke-width:3px,stroke-dasharray:6 4
  classDef join fill:#fde68a,stroke:#b45309,stroke-width:2px,color:#451a03
  class implement_slice,implementers,fix_slice,fixers scheduler
  class spawn_review,review subflow
  class implement,judged join

```

Read it as: each box is a state, each arrow is labelled with the outcome
the run records to take it (`state record pick.loop`). `skip_derisk`,
`skip_refine`, `skip_refactor` and `skip_polish` are where Fuel decides
(see [Fuel skips](#where-fuel-skips-a-step)).
Three kinds of state go on with no record. The
[legend at the top](#flows) styles those that schedule work, start child
runs or join:

- a fork goes on at once: `slice.done` lands the run on the
  `implementers` await;
- an await ends by itself once all it waits on is settled: every
  researcher, slice, reviewer or child run;
- a join (`implement`, `judged`) passes at once after its await.

## 10x

Many engineers in parallel:

1. Agree on a plan, like the engineer.
2. Break it into tasks: a dependency graph (`state task add --after`).
   Tasks change or drop at any step. An id is never reused, and a cycle is
   refused.
3. Start one engineer child run per ready task: a task whose dependencies
   are merged. The `engineers` await ends by itself once every live task
   is settled; then merge their PRs.
4. `merge.next_round` loops back to plan the next round in the same run.
5. `merge.done` leads to `gaps`: the lead triages the gaps of the whole
   run, every child engineer run's included. Each child ran its own
   `gaps` step first.

Source: [`TenX.hs`](https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Flow/Role/TenX.hs#L29).

```mermaid

stateDiagram-v2
  direction TB
  state "gather/researchers" as gather__researchers
  state "gather/notes" as gather__notes
  state "gather/research" as gather__research
  state "derisk/researchers" as derisk__researchers
  state "derisk/notes" as derisk__notes
  state "derisk/derisk_research" as derisk__derisk_research
  [*] --> fuel
  fuel --> gather: set
  gather --> gather__researchers: enough
  gather --> interview: interview
  gather --> gather__research: research
  gather__researchers --> gather__notes: done
  gather__researchers --> gather__researchers: handed_back
  gather__notes --> skip_derisk: done
  gather__research --> gather: spawned
  interview --> gather: asked
  skip_derisk --> derisk: run
  skip_derisk --> plan: skip
  derisk --> derisk__researchers: enough
  derisk --> derisk_interview: interview
  derisk --> derisk__derisk_research: research
  derisk__researchers --> derisk__notes: done
  derisk__researchers --> derisk__researchers: handed_back
  derisk__notes --> plan: done
  derisk__derisk_research --> derisk: spawned
  derisk_interview --> derisk: asked
  plan --> skip_refine: done
  skip_refine --> simplify_plan: run
  skip_refine --> present: skip
  simplify_plan --> generalize_plan: done
  generalize_plan --> standards_plan: done
  standards_plan --> align_plan: done
  align_plan --> present: done
  present --> confirm: done
  confirm --> adjust: adjusted
  confirm --> breakdown: confirmed
  confirm --> present: questions
  adjust --> gather: done
  breakdown --> spawn_engineers: done
  spawn_engineers --> engineers: each_done
  spawn_engineers --> spawn_engineers: spawned
  engineers --> merge: done
  engineers --> engineers: handed_back
  merge --> gaps: done
  merge --> gather: next_round
  gaps --> [*]: done
  classDef schedsub fill:#dbeafe,color:#1e3a8a,stroke:#9333ea,stroke-width:3px,stroke-dasharray:6 4
  class spawn_engineers,engineers schedsub

```

Each child is a full engineer run of its own, with its own log, linked to the
10x run as its parent (see [RUN-LOOP](RUN-LOOP.md#the-run-store)).

## Architect

A talk with the user about a design, on the levels Idea > Requirements >
Principles > Information flow > Architecture > Implementation. Each round
the agent picks one:

- explain, at the level the question needs, noting each finding with its
  level as a label;
- ask the user design questions;
- spawn a researcher on a fact gap, or a review-lead on code, in the
  background;
- finalize a settled design: derisk, plan, refine, present and confirm, as
  the engineer does, into `design-<slug>.md`; `adopt` hands it back to the
  talk, which delivers it as an issue, a repo doc or notes only;
- write a prompt for an engineer or a 10x: given to the user, or, for an
  engineer, spawned as a child run with no second confirm. Given prompts
  have no cap; a second spawned engineer needs the user's yes.

One run yields many designs and prompts. `enough` waits for every researcher
and merges their notes, then waits for every review-lead and child engineer.
The end names the notes, each design, issue and prompt, and each child's PR.
Source: [`Architect/Logic/Flow.hs`](../../kernel/features/flows/architect/Flows/Architect/Logic/Flow.hs).

```mermaid

stateDiagram-v2
  direction TB
  state "architect/researchers" as architect__researchers
  state "architect/notes" as architect__notes
  state "architect/research" as architect__research
  state "review/review_code" as review__review_code
  state "derisk/researchers" as derisk__researchers
  state "derisk/notes" as derisk__notes
  state "derisk/derisk_research" as derisk__derisk_research
  state "spawn/brief" as spawn__brief
  state "10x/brief" as 10x__brief
  state "review/reviewers" as review__reviewers
  [*] --> fuel
  fuel --> architect: set
  architect --> discuss: discuss
  architect --> architect__researchers: enough
  architect --> explain: explain
  architect --> skip_derisk: finalize
  architect --> prompt_kind: prompt
  architect --> architect__research: research
  architect --> review__review_code: review
  architect__researchers --> architect__notes: done
  architect__researchers --> architect__researchers: handed_back
  architect__notes --> review__reviewers: done
  architect__research --> architect: spawned
  discuss --> architect: asked
  explain --> architect: done
  review__review_code --> architect: spawned
  skip_derisk --> derisk: run
  skip_derisk --> plan: skip
  derisk --> derisk__researchers: enough
  derisk --> derisk_interview: interview
  derisk --> derisk__derisk_research: research
  derisk__researchers --> derisk__notes: done
  derisk__researchers --> derisk__researchers: handed_back
  derisk__notes --> plan: done
  derisk__derisk_research --> derisk: spawned
  derisk_interview --> derisk: asked
  plan --> skip_refine: done
  skip_refine --> simplify_plan: run
  skip_refine --> present: skip
  simplify_plan --> generalize_plan: done
  generalize_plan --> standards_plan: done
  standards_plan --> align_plan: done
  align_plan --> present: done
  present --> confirm: done
  confirm --> adjust: adjusted
  confirm --> adopt: confirmed
  confirm --> present: questions
  adjust --> skip_derisk: done
  adopt --> deliver: done
  deliver --> doc: doc
  deliver --> ticket: issue
  deliver --> architect: notes
  ticket --> architect: written
  doc --> architect: written
  prompt_kind --> 10x__brief: 10x
  prompt_kind --> prompt_how: engineer
  prompt_how --> brief: give
  prompt_how --> spawn__brief: spawn
  brief --> architect: written
  spawn__brief --> spawn_delegates: written
  spawn_delegates --> architect: spawned
  10x__brief --> architect: written
  review__reviewers --> delegates: done
  review__reviewers --> review__reviewers: handed_back
  delegates --> [*]: done
  delegates --> delegates: handed_back
  classDef subflow stroke:#9333ea,stroke-width:3px,stroke-dasharray:6 4
  class spawn_delegates,delegates subflow

```

## Upgrader

Brings a repo to the agent setup standard. The lead runs the detector,
then picks a mode: `stop` ends at the report, `bootstrap` goes on. It
gathers and interviews, then derisks, plans, refines, presents and
confirms, as the engineer does. `adopt` takes the plan, `ticket` files
one scrubbed epic issue, and `10x/brief` writes a /10x-engineer prompt.
Source: [`Upgrader/Logic/Flow.hs`](../../kernel/features/flows/upgrader/Flows/Upgrader/Logic/Flow.hs).

```mermaid

stateDiagram-v2
  direction TB
  state "gather/researchers" as gather__researchers
  state "gather/notes" as gather__notes
  state "gather/research" as gather__research
  state "derisk/researchers" as derisk__researchers
  state "derisk/notes" as derisk__notes
  state "derisk/derisk_research" as derisk__derisk_research
  state "10x/brief" as 10x__brief
  [*] --> fuel
  fuel --> detect: set
  detect --> mode: done
  mode --> gather: bootstrap
  mode --> [*]: stop
  gather --> gather__researchers: enough
  gather --> interview: interview
  gather --> gather__research: research
  gather__researchers --> gather__notes: done
  gather__researchers --> gather__researchers: handed_back
  gather__notes --> skip_derisk: done
  gather__research --> gather: spawned
  interview --> gather: asked
  skip_derisk --> derisk: run
  skip_derisk --> plan: skip
  derisk --> derisk__researchers: enough
  derisk --> derisk_interview: interview
  derisk --> derisk__derisk_research: research
  derisk__researchers --> derisk__notes: done
  derisk__researchers --> derisk__researchers: handed_back
  derisk__notes --> plan: done
  derisk__derisk_research --> derisk: spawned
  derisk_interview --> derisk: asked
  plan --> skip_refine: done
  skip_refine --> simplify_plan: run
  skip_refine --> present: skip
  simplify_plan --> generalize_plan: done
  generalize_plan --> standards_plan: done
  standards_plan --> align_plan: done
  align_plan --> present: done
  present --> confirm: done
  confirm --> adjust: adjusted
  confirm --> adopt: confirmed
  confirm --> present: questions
  adjust --> skip_derisk: done
  adopt --> ticket: done
  ticket --> 10x__brief: written
  10x__brief --> [*]: written

```

## Fleet

One lead that stays open for weeks. `fleet` is its hub: `research` spawns a
researcher and returns there at once, and each hand-back lands there too.
`enough` ends the run: it waits for the researchers still out, then merges
their notes.
Source: [`Chief/Logic/Flow.hs`](../../kernel/features/flows/chief/Flows/Chief/Logic/Flow.hs).

```mermaid

stateDiagram-v2
  direction TB
  state "fleet/researchers" as fleet__researchers
  state "fleet/notes" as fleet__notes
  state "fleet/research" as fleet__research
  [*] --> fuel
  fuel --> fleet: set
  fleet --> fleet__researchers: enough
  fleet --> fleet__research: research
  fleet__researchers --> fleet__notes: done
  fleet__researchers --> fleet__researchers: handed_back
  fleet__notes --> [*]: done
  fleet__research --> fleet: spawned

```

## Review

One review of a PR, or of the diff from a base, led by the review-lead:

1. Set the Fuel. It sizes the caps and the lanes; it never skips a stage.
   Low seeds house-rules and blockers alone, on every tier. At Low a
   reviewer's unread files stay unread and the report lists them; above
   Low a fresh successor reads them (continuing the same reviewer is the
   separate task `reviewer-resume`).
2. **Gather**: `state next` logs the PR, its diff and the repo's rules.
   The `risk` loop is the risk block the engineer's `derisk` shares. A
   standalone run spawns the skeptic, and its hand-back with facts is
   enough: no second researcher is forced. A FAILED skeptic is respawned
   as a skeptic. FAILED or blank hand-backs never become sources. A
   child run of an engineer inherits the parent's gather research as its
   code context and its `derisk` hand-backs as its risk. The kernel
   records `risk.enough` and `risk/notes.done` for it in the same write,
   so the lead spends no turn there
   ([ADR 0025](../adr/0025-review-shards-on-the-work-graph.md)).
3. **Plan the review** at `review_plan`: its advice prints the PR body,
   the risk, the repo's rules, the code context, the linked issue and the
   similar PRs, in that order, up to its cap. Then the requirements (`R1`, `R2`,
   ...) in groups. A child run reads its parent's requirements. A
   standalone run adds them first, with `state requirement add`.
   - For a large diff, split it into shards by context with
     `state shard add <id> --assign <path>...`. Every shard starts with
     the first reviewers.
   - Every file must sit in some shard, at most 12 files of the diff a
     shard. Two or more shards hold the `seams` shard.
   - `state record review_plan.done <tier> <groups>` records the tier and
     facts. The kernel seeds the locked reviewers from them by one rule,
     house-rules always.
   - Each locked lane reviews each shard. A `--tests` shard holds tests
     alone, so blockers, regressions and data-model skip it. Requirement groups go on
     `seams`, or the only shard. The slots per plan are capped
     ([ADR 0025](../adr/0025-review-shards-on-the-work-graph.md)).
4. **Fork** one reviewer per slot, a lane or group on a shard. All slots
   run in parallel, up to the in-flight cap, `seams` among them. The kernel parses each hand-back into coverage,
   findings and verdicts. Their await goes on by itself once every slot
   is done.
5. **Triage** at `triage`: `state record triage.done` with one
   `--decide <finding>=kept:<severity>:<category>` or `dropped:<reason>`
   per logged finding, an optional `--note <finding>=<text>` per discard,
   and one `--verdict` per live requirement. A reviewer's text
   the kernel did not read is a concern, `<round>.<reviewer>.c<k>`: the
   lead raises the findings it holds with `state concern raise`, or drops
   it with `--decide <concern>=dropped:<reason>`. The kernel refuses the
   triage while a finding or concern is undecided, and derives from it
   the judgement a parent engineer picks from.
6. **Hand back** once: `state record handback.done --assessment "<text>"`.
   The kernel renders the report and derives the verdict from the kept
   findings and the requirement verdicts.

Source: `reviewRun` in [`Block.hs`](../../kernel/features/flows/blocks/Flows/Blocks/Logic/Block.hs),
the seed rule in [`Seed.hs`](../../kernel/features/facts/review/Facts/Review/Logic/Seed.hs),
the slots and caps in [`Evolve.hs`](../../kernel/features/facts/review/Facts/Review/Logic/Evolve.hs).
It runs three ways:

- standalone: `state init --flow review --pr <url>` or `--base <ref>`;
- as a child run: the same with `--parent <run>`, as the engineer's
  `spawn_review` starts it;
- as a worker: a review-lead spawned with no run runs no review run, and
  `state reviewers` prints the same rule's set for it.

The [review-lead role](../../frontend/roles/review-lead/role.md)
says when it leads a run.

```mermaid

stateDiagram-v2
  direction TB
  state "risk/researchers" as risk__researchers
  state "risk/notes" as risk__notes
  state "risk/derisk_research" as risk__derisk_research
  [*] --> fuel
  fuel --> gather: set
  gather --> risk: done
  risk --> risk__researchers: enough
  risk --> risk__derisk_research: research
  risk__researchers --> risk__notes: done
  risk__researchers --> risk__researchers: handed_back
  risk__notes --> review_plan: done
  risk__derisk_research --> risk: spawned
  review_plan --> review_group: done
  review_group --> review_agents: each_done
  review_group --> review_group: spawned
  review_agents --> triage: done
  review_agents --> review_agents: handed_back
  triage --> handback: done
  triage --> review_plan: regroup
  handback --> [*]: done
  classDef scheduler fill:#dbeafe,stroke:#2563eb,stroke-width:2px,color:#1e3a8a
  class review_group,review_agents scheduler

```

## PR review

The same review, built for CI on any PR, led by the review-lead. It
differs from [Review](#review) in four places:

1. The skeptic forks once, beside `review_plan`, within the call budget
   its brief names (the review-lead's Skeptic calls row). Each regroup
   awaits it, and `risk/notes` lists its causes.
2. **Owners** at `owners`: the lead gives each cause a planted lane as
   its owner, or settles it, before the reviewers spawn. The kernel
   refuses `owners.done` while a cause has no owner.
3. The kernel drops each finding outside the PR's diff as it is raised, so
   the lead decides only the rest at `triage`
   ([ADR 0025](../adr/0025-review-shards-on-the-work-graph.md)).
4. **Verify** at `verifiers`: as triage is done the kernel plants the
   kept findings in verifier groups, up to the Fuel cap, and records
   `verify_plan.done` itself. A verifier checks each group. The run
   goes on once every group is settled.

Source: `prReview` in [`Flow.hs`](../../kernel/features/flows/review/Flows/Review/Logic/Flow.hs).
It starts with `state init --flow pr-review --pr <url>`.
[`reviewer-eval.yml`](../../.github/workflows/reviewer-eval.yml) measures if it
still finds real bugs: started by hand, never a gate
([when to run it](../../.claude/rules/evals.md)).

```mermaid

stateDiagram-v2
  direction TB
  state "risk/derisk_research" as risk__derisk_research
  state "risk/researchers" as risk__researchers
  state "risk/notes" as risk__notes
  [*] --> fuel
  fuel --> gather: set
  gather --> risk__derisk_research: done
  risk__derisk_research --> review_plan: spawned
  review_plan --> risk__researchers: done
  risk__researchers --> risk__notes: done
  risk__researchers --> risk__researchers: handed_back
  risk__notes --> owners: done
  owners --> review_group: done
  review_group --> review_agents: each_done
  review_group --> review_group: spawned
  review_agents --> triage: done
  review_agents --> review_agents: handed_back
  triage --> verify_plan: done
  triage --> review_plan: regroup
  verify_plan --> verify: done
  verify --> verifiers: each_done
  verify --> verify: spawned
  verifiers --> verified: done
  verifiers --> verifiers: handed_back
  verified --> handback: done
  handback --> [*]: done
  classDef scheduler fill:#dbeafe,stroke:#2563eb,stroke-width:2px,color:#1e3a8a
  classDef join fill:#fde68a,stroke:#b45309,stroke-width:2px,color:#451a03
  class review_group,review_agents,verify,verifiers scheduler
  class verified join

```

## Who runs each state

| Runner | States | What it does |
|---|---|---|
| lead (`you` in `state render states`) | `fuel`, `gather`, `interview`, `plan`, `present`, `confirm`, `draft`, `slice`, `pick`, `fix`, `await_ci`, `ready`, `gaps`, `breakdown`, `merge`, `review_plan`, `triage`, `handback`, ... | decides, asks the user, records outcomes. A review-lead never asks the user: it answers every question itself |
| `researcher` | `research`, `derisk_research` | finds facts |
| `skeptic` (researcher family) | `derisk_research` | runs a pre-mortem on the notes so far: how could the work fail? |
| `second-opinion` (researcher family) | `research`, chief's only | answers one question alone, blind to chief's pick, or says `UNSURE`. On a permission of the user's: advice on a plan or question, never a gate |
| `simplify-plan` | `simplify_plan` | reports where a plan could be simpler |
| `generalizer` | `generalize_plan` | reports special cases one clean concept could cover |
| `standards-plan` | `standards_plan` | reports where a plan could follow a standard |
| `align-plan` | `align_plan` | reports where a plan breaks the engineering instructions |
| `reviewer` family | `review_group` | reviews one slot: one locked lane, as `<lane>-reviewer`, or one requirement group, as `requirement-reviewer`, on one shard or the whole diff |
| `implementer` | `implement_slice` | builds one slice of the plan |
| `refactorer` | `refactor` | one refactor pass |
| `review-lead` | `re_review` | one review pass of the fix; round 1 is a child review run, which a review-lead leads |
| `fixer` | `fix_slice` | fixes one fix slice: its share of the findings a pick chose |
| `pr-describer` | `describe` | writes the PR body in the full format, row R0, and fixes the final round's rows |
| `pr-visualizer` | `visual` | fills a missing visual in the PR body, row V0 |
| `pr-simplifier` | `simplify_pr` | checks the PR body's blocks and that a reader can follow the change from the open part, row S0. Never cuts the Approach. Hands back `Simplified: <sha>` |
| `ci-fixer` | `fix_pr` | fixes red CI or rebases, and edits the body when the fix changes it |
| await | `*/researchers`, `implementers`, `fixers`, `review`, `review_agents`, `engineers`, `delegates` | waits for every worker or child run to hand back. An await over child runs (`review`, `engineers`, `delegates`) counts only the child runs: the span the spawn hook opens for each is telemetry |
| join | `implement`, `judged` | passes at once after its await: no one records it |
| fan-out | `spawn_engineers`, `spawn_delegates`, `spawn_review` | starts one child run per task, or one child review run |

The lead is the agent that ran the flow's skill (`/engineer`,
`/10x-engineer`, `/architect`, `/upgrader`, `/chief`), or the review-lead that leads a
review run (the `review-lead` role); every other runner is a subagent
with a narrow role. Each step's runner is one row of
[`flows/steps.nix`](../../frontend/flows/steps.nix),
and each role's tools are derived from the rows it runs
([`lib/derive.nix`](../../frontend/lib/derive.nix);
see [ARCHITECTURE](ARCHITECTURE.md)).

## Where Fuel skips a step

Four blocks are optional, each behind its own `skip_*` state:

| Block | Its steps | In flows |
|---|---|---|
| `derisk` | `derisk` and its research, so the skeptic too | engineer, 10x, architect, upgrader |
| `refine` | `simplify_plan`, `generalize_plan`, `standards_plan`, `align_plan` | engineer, 10x, architect, upgrader |
| `refactor` | `refactor` | engineer |
| `polish` | `visual`, `simplify_pr` | engineer |

When each runs, by Fuel, is a row of the lead's Fuel rows: the Derisk,
Refine, Refactor and Polish rows of the
[engineer's Fuel rows](../../frontend/skills/custom/engineer/SKILL.md#fuel-rows),
which `state next` prints at the run's Fuel. The kernel is their one
source, so this page does not copy their cells. Every other step runs at every Fuel, `review`, `describe` and `gaps` among them (the
Keep law in [CATEGORY-THEORY](CATEGORY-THEORY.md#fuel)).

Fuel, the run's effort level ([GUARDRAILS](GUARDRAILS.md#fuel-and-caps)),
sizes every cap ([The caps](#the-caps)) and decides the skips. At a `skip_*` state
the kernel records `run` or `skip` itself from the Fuel and the changed lines;
the agent decides only when the kernel cannot read the changed lines. A
live `state record` of the block's first step at its `skip_*` state is
refused, as is a `run` the Fuel always skips. A log stored before a block
became optional still replays: the fold reads that first step's event at
the `skip_*` state as its `run`.

Sources: `lowSkips` in
[`Fuel.hs`](../../kernel/shared/Shared/Stored/Fuel.hs),
each block's `skippableBlock` in
[`Block.hs`](../../kernel/features/flows/blocks/Flows/Blocks/Logic/Block.hs), and
`due` in [`Next.hs`](../../kernel/app/App/Next.hs),
where the kernel takes the skip.
A run that never set its Fuel counts as Max.

## The caps

Every loop in a flow holds a capped step. Every loop but a talk the user
drives is bounded between overrides. Each cap counts one thing (a meter) and
is sized by the run's Fuel. The meters, the work graph's caps (slices, reviewers, requirement
groups), their limits and what happens at each cap are in
[GUARDRAILS: Fuel and caps](GUARDRAILS.md#fuel-and-caps).

## Keeping this page true

The seven state diagrams above are checked, not trusted. The Nix check
`rendered` ([`kernel/rendered.nix`](../../kernel/rendered.nix), part of
`checks.<system>.agents`) runs `state render mermaid --flow <flow>` for each
flow and fails when this page does not hold the output exactly, as a whole
block between blank lines. To update the page after a flow change, paste
what the check prints.

## Decisions

The flow core and its effects are in
[ADR 0020](../adr/0020-flow-core-from-sums-and-elgot.md); the work graph
that schedules tasks, slices and reviewers in
[ADR 0024](../adr/0024-work-graph-folded-from-edits.md); a review's shards
and seams on it in
[ADR 0025](../adr/0025-review-shards-on-the-work-graph.md); how a run moves
through one is in [RUN-LOOP](RUN-LOOP.md); the caps and who answers what are
in [GUARDRAILS](GUARDRAILS.md).
