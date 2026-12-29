# A review's shards are reviewer slots on the work graph

## Context

One reviewer cannot hold a big pull request's whole diff in context, and
someone must look at how the parts fit together. A review runs headless
in CI, where no one can answer a question. A child review of an engineer
run already holds the research its parent gathered, so it should not pay
for it twice.

```text
fuel > gather > risk loop > reviewCore
reviewCore = regroup loop ( review_plan > reviewers (parallel) > triage ) > handback

review_plan:   shard api    shard ui    shard seams
                   |            |             |
reviewers:     lane@api     lane@ui     lane@seams    <- in parallel
```

## Decision

- **One review run.** `reviewRun` is `fuel > gather > risk > reviewCore`,
  and `reviewCore` is the regroup loop over `review_plan`, the reviewers
  and a capped triage, then the hand-back
  ([`Block.hs`](../../kernel/features/flows/blocks/Flows/Blocks/Logic/Block.hs)).
  It stands alone or runs as a child, each the same graph. The verdict and
  the report are pure functions of the log, not steps.
- **CI's `pr-review` flow is the same core with three more steps**
  (`prReview` in
  [`Flow.hs`](../../kernel/features/flows/review/Flows/Review/Logic/Flow.hs)):
  the skeptic forks beside `review_plan`,
  an `owners` step gives each risk cause a lane before the reviewers
  spawn, and after triage the kernel plants the kept findings in verifier
  groups (`verify_plan`, `verifiers`). Drawn in
  [FLOWS: PR review](../harness/FLOWS.md#pr-review).
- **The gather costs a child no lead turn.** One pure function over the
  parent's start decides the gather write (`gatherWrite`). A child of an
  engineer run inherits the parent's gather research as the code context
  and its `derisk` hand-backs as the risk, each even when empty. In the
  same write the kernel records `risk.enough` and the risk notes, so no
  skeptic spawns. Any other review writes an empty code context and runs
  the `risk` loop itself: a skeptic's pre-mortem, whose hand-back with
  facts is enough.
- **Only research is a source.** A hand-back is a source when its token
  is READY, NEEDS_DECISION or BLOCKED and its text after line 1 is not
  blank. FAILED and AWAIT never are. One predicate decides it, for the
  sources and for whether a skeptic's hand-back counts. A FAILED skeptic
  is respawned as a skeptic.
- **Readers see sources in `BodyKind` order**: the PR body, the risk, the
  repo's rules, the code context, the linked issue, the similar PRs, the
  earlier threads, the ADR index. The plan lead reads them all. A
  reviewer's packet holds all but the similar PRs. A verifier reads the
  PR body only when its author is trusted (capped at 1500 chars), then the
  repo's rules, the earlier threads and the ADR index (3433 each), 12600 in
  all. Its earlier threads are its own view: the threads on its group's
  files first, then the rest in time order, then app bots' comments. Ours
  and the bots' are labelled unverified automated claims, quoted line by
  line and capped at 600 chars. The view is fitted to its share before it
  is fenced: claims drop first, then the longest human body is cut, then
  humans drop
  ([`BodyKind.hs`](../../kernel/features/facts/review/Facts/Review/Data/Stored/BodyKind.hs),
  [`Conversation.hs`](../../kernel/features/facts/review/Facts/Review/Logic/Conversation.hs)).
  Only a quoted code line proves a finding. A source cut at its reader's
  cap names the `state sql` that reads it.
- **A slot is a reviewer on a shard.** `Slot {reviewer, shard}`, with
  `ShardRef = WholeDiff | Planned ShardId`
  ([`Slot.hs`](../../kernel/features/facts/review/Facts/Review/Data/Stored/Slot.hs)).
  A review that plans no shard reviews the whole diff.
- **Shards ride the reviewer `Kind`** of ADR 0024, keyed by slot
  ([`Evolve.hs`](../../kernel/features/facts/review/Facts/Review/Logic/Evolve.hs)).
  No slot waits on another: every shard starts with the first reviewers,
  as the work graph's antichain.
- **The lead plans shards by context** at `review_plan`:

  ```text
  state shard add <id> --title <t> --why <w> --assign <path>... [--context <path>]... [--port <path>]... [--tests]
  state shard drop <id>
  state shard defer <path> --why <w>
  ```

  `state shard add` refuses a shard covering more than 12 files of the
  diff (`maxShardFiles`), a `--port` path neither in the checkout nor
  deleted by the diff, a tests-only `seams`, and a shard planned after a
  whole-diff read (`MixedShards`)
  ([`plannable`](../../kernel/features/facts/review/Facts/Review/Logic/Decide.hs)).
  `defer` leaves files out of the plan for a reason; they still count as
  unread. As `review_plan.done` is recorded the kernel checks the plan
  (`planHolds`): every file of the diff sits in some shard and every
  assigned path covers a file (Partition), and two or more shards hold
  `seams`, else `SeamsMissing`. These checks run in the commands, never in
  the fold, so every log replays.
- **`seams` is a plain shard with a reserved id**
  ([`Id.hs`](../../kernel/shared/Shared/Stored/Id.hs)) for the
  files where the others meet. Every locked lane reviews every shard. A
  bug lane's slot (blockers, regressions, data-model) reads one shard; a
  house-rules or tests slot reads two named ones adjacent in the plan,
  `seams` aside (`shardsPerReviewer` in
  [`Seed.hs`](../../kernel/features/facts/review/Facts/Review/Logic/Seed.hs)).
  `seams` stays single. A `--tests` shard plants no slot of a single lane.
  Requirement groups go on `seams`, or on the only shard. A slot's packet
  holds its shard, the other shards and the sources
  ([`Packet.hs`](../../kernel/features/facts/review/Facts/Review/View/Packet.hs)).
- **Caps by Fuel bound the cost.** The reviewer kind caps the slots one
  plan may plant (refused at `review_plan.done`), the attempts per slot (4)
  and the workers in flight (24). The values are in
  [GUARDRAILS: Fuel and caps](../harness/GUARDRAILS.md#fuel-and-caps).
  Fuel sizes caps and lanes; it never skips a stage of a review. Low seeds
  house-rules and blockers alone, on every tier, sensitive and docs-only
  too (`lockedReviewers` in
  [`Seed.hs`](../../kernel/features/facts/review/Facts/Review/Logic/Seed.hs)).
  The kernel's default
  Fuel is Max; the reusable workflow
  [`pr-review.yml`](../../.github/workflows/pr-review.yml) defaults its
  `fuel` input to `balanced`.
- **The kernel reads the hand-back.** A reviewer hands back `READY`, then
  its Coverage, Findings and Requirements blocks. The kernel parses them
  into the files it read, its findings and its requirement verdicts
  ([`Handback.hs`](../../kernel/features/facts/review/Facts/Review/Logic/Handback.hs)).
  The parse is total, as is the verifier's
  ([Total parsing of model output](../../.claude/rules/agents-kernel.md#total-parsing-of-model-output)).
  A finding's place reads leniently, a finding with no severity stays
  Minor until triage, and what does not read becomes the slot's concern,
  which the lead raises as findings or drops at triage. A hand-back the
  log refuses counts as FAILED and is retried. A slot's `Gap:` lines are
  logged however it settles.
- **Unread files: Fuel decides whether, the backend decides how.** A
  locked lane's slot on a planned shard that left files unread is covered
  at Balanced and Max. At Low the files stay unread: the slot settles, and
  the rendered review lists them under "Files not read" (`unreadFiles` in
  [`Fuel.hs`](../../kernel/shared/Shared/Stored/Fuel.hs)).
  `cover` in
  [`Attempt.hs`](../../kernel/features/processes/handbacks/Processes/Handbacks/Logic/Attempt.hs)
  picks how:
  - **Resume first.** Where the harness can continue an agent (env
    `STATE_CONTINUER`, Claude Code's `SendMessage`), the kernel advises
    `RESUME <agent> --reviewer <slot>` and the message to send: the files
    left, a fresh tool budget, no finding twice. The same agent keeps its
    context and cache. Its continuation span lands in the same slot, and
    the review-lead runs `state await` until it hands back.
  - **Fresh successor as fallback**, told which files are left: where the
    harness continues no agent (OpenCode), when the agent was resumed
    once already, or when the resume did not hand back within 10 minutes
    of the hand-back that left the files. Past that window `state await`
    records `reviewer_stopped`, and a late hand-back changes nothing.
- **The merge verdict is a join.** The worst kept severity sets it, and a
  Not met requirement makes it at least Changes needed in an engineer's
  child review; in `pr-review` it alone never changes the verdict.
  Unverified sets nothing. A review short of the data a verdict needs gives none:
  `Incomplete`, with each shortfall
  ([`Finding.hs`](../../kernel/features/facts/review/Facts/Review/Data/Stored/Finding.hs)).
- **`pr-review` is precise over recall.** A finding posted inline or
  counted is proven and serious; when unsure, the review stays quiet.
  - Only Proven counts. A verifier-proven finding posts inline and counts
    at the verifier's severity. A Potential finding is Proven only with a
    reach for its assumption. An unproven or never-checked one goes to a
    collapsed list and never counts. A disproven one is dropped
    ([`Verification.hs`](../../kernel/features/facts/review/Facts/Review/Logic/Verification.hs)).
  - A triage Blocker or Major the verifiers leave unsettled is a
    shortfall: the verdict is `Incomplete`, never Mergeable.
  - Every finding carries one Exposure word: Unshipped, Exposed, Stored,
    Published or Internal. At treatment the kernel clamps a finding's
    severity to the lowest of the verifier's severity, its Exposure cap,
    its category cap and its code cap. A finding whose every place is
    test code is Unshipped. A missing or unparsed Exposure takes the
    lowest cap. `bar.md` names the words; the kernel holds the caps.
  - Requirement, rule, docs and ADR findings never block.
  - The engineer flow's child review keeps its verdict and has no clamp.
- **`pr-review` drops a finding outside the diff.** The kernel does it, at
  every severity, by the reviewer's location alone (`place` in
  [`Place.hs`](../../kernel/features/facts/review/Facts/Review/Logic/Place.hs)).
  A `review` keeps such a finding for its lead to decide.

  ```text
  reviewer's hand-back | state concern raise
          |
          v
  finding logged --> place --> Inside  --> triage --> verifiers --> PR
                       |
                       +-----> Outside --> dropped:outside_diff, log only
  ```

  - Inside means its lines share one with a hunk, the 3 context lines
    included. Lines elsewhere, no line, or a file not in the diff are
    outside. Lines are the new file's: for a deleted line, the reviewer
    cites the nearest line left in its hunk. When the diff breaks code
    elsewhere, the reviewer cites the changed line and names the broken
    place in the why.
  - This is reviewdog's `-filter-mode diff_context`, with one deviation. A
    changed file whose hunks hold no line (deleted, binary, or `-diff` in
    `.gitattributes`) is inside, with or without a line. Else a pull
    request could silence its own review with one attribute line.
  - It is judged once, as the finding is raised, so a drop costs no lead
    decision and no verifier. A replay reads the logged drop, and a finding
    from an earlier round is not judged again.
  - The lead cannot bring a drop back: triage refuses any other decision on
    it (`NotInDiff`).
  - The PR neither shows nor counts this round's `outside_diff` drops, the
    kernel's or the lead's. The run log and `state report review` keep them.
  - A requirement's Not met reason stays on the PR, even when it tells of a
    dropped finding's defect. It answers whether the PR does what it
    promises. It is no finding and never sets the verdict.
  - A comment sits on the reviewer's line, the one known to be inside. The
    verifier's quote names its own place when that differs.
- **A review never asks the user.** The review-lead sits on its own rung,
  `ReviewLead`, which answers every kind of question and forwards none
  ([`Role.hs`](../../kernel/run/Run/Role.hs),
  [`Question.hs`](../../kernel/features/facts/questions/Facts/Questions/Data/Stored/Question.hs)).
- **House-rules is always locked.** Every review seeds the house-rules
  lane, at any Fuel, tier or facts.

### Laws

Test paths are under `kernel/` unless named in full.

| Law | Rule | Test |
|---|---|---|
| Partition | a plan is refused exactly when a file is in no shard, naming each one | `features/facts/review/tests/Facts/Review/Logic/DecideSpec.hs` |
| Seams | two or more shards hold `seams`; dropping any other shard keeps a plan that holds | `DecideSpec.hs`, `app/tests/App/Shell/ReviewRunSpec.hs` |
| Shard size | `state shard add` refuses a shard over 12 files of the diff, deferred ones aside, or porting from a path neither in the checkout nor deleted | `DecideSpec.hs`, `ReviewRunSpec.hs` |
| Bounded | a plan past the cap at a Fuel is past it at every lower Fuel | `DecideSpec.hs` |
| In flight | never more workers in flight than the in-flight cap | `features/facts/review/tests/Facts/Review/Logic/EvolveSpec.hs` |
| Locked | no sequence of operations drops a locked reviewer once planted | `EvolveSpec.hs` |
| Low lanes | at Low the kernel seeds house-rules and blockers alone, whatever the tier, facts and groups | `features/facts/review/tests/Facts/Review/Logic/SeedSpec.hs` |
| Low unread | at Low a READY that left files unread settles its slot, with no successor; no level leaves unread what a lower one hands on | `app/tests/App/Shell/ReviewRunSpec.hs`, `shared/tests/Shared/Stored/FuelSpec.hs` `unread_files_is_monotone` |
| Sources | no FAILED, AWAIT or blank hand-back is a source; every READY, NEEDS_DECISION or BLOCKED one with text is | `run/tests/Run/FoldSpec.hs` |
| No lead turn | a child of an engineer run reaches `review_plan` with no lead record | `app/tests/App/Shell/ChildReviewSpec.hs` |
| Skeptic only | a standalone review spawns only the skeptic before `review_plan` | `ReviewRunSpec.hs` |
| Readers | the plan lead reads the similar PRs, a reviewer never | `features/facts/review/tests/Facts/Review/Data/Stored/BodyKindSpec.hs`, `features/facts/review/tests/Facts/Review/View/PacketSpec.hs` |
| Pure packet | the same log gives a slot the same packet | `PacketSpec.hs` |
| Verdict | the worst kept severity sets the verdict; in a `review`, Not met makes it at least Changes needed | `features/facts/review/tests/Facts/Review/Data/Stored/FindingSpec.hs` |
| Total parse | any text reads as a block and its errors; every finding bullet is kept as a finding or as an error | `features/facts/review/tests/Facts/Review/Logic/HandbackSpec.hs` |
| Only quieter | in `pr-review` the clamp never raises a finding's severity | `features/facts/review/tests/Facts/Review/Logic/ClampSpec.hs` |
| Missing is quiet | a missing or unparsed Exposure takes the lowest cap | `ClampSpec.hs`, `FindingSpec.hs` |
| Only proven counts | the `pr-review` verdict reads Proven findings only | `features/facts/review/tests/Facts/Review/View/RenderSpec.hs` |
| Unsettled is honest | an unsettled triage Blocker or Major gives `Incomplete`; adding or raising a finding never moves the verdict toward Mergeable | `features/facts/review/tests/Facts/Review/View/RenderSpec.hs` |
| On the diff | in `pr-review` a finding outside the diff is dropped as it is raised, and the PR reads as if it never was; a `review` keeps it | `RenderSpec.hs`, `ReviewRunSpec.hs`, `features/processes/handbacks/tests/Processes/Handbacks/Logic/AttemptSpec.hs` |
| Antichain | slots run at once, seams among them | the end-to-end test in `apps/pr-review/test_post.py` |

## Consequences

- A big pull request is reviewed shard by shard, in parallel, the seams
  among them. The work graph needs no new scheduler.
- A child review spends no lead turn before `review_plan`, and a
  standalone review spawns only the skeptic before it.
- `pr-review` trades recall for precision. A real Blocker the verifier
  cannot settle is not posted inline, and a real secret in a test fixture
  posts as Minor. A real finding cited outside the diff is lost to the PR.
- Known gaps:
  - A pre-existing issue within 3 lines of a change can still post: its
    location cannot tell it apart.
  - A file only renamed, or with only its mode changed, has no hunk, so all
    its findings are inside.
  - Rust doctests and other in-file tests outside a `#[cfg(test)]` hunk
    are not detected as test code.
  - Low Fuel's slot cap leaves little room for shards: every locked lane
    reviews every shard, so a big pull request at Low gets few shards.
  - The gather reads the repo's rules from the pull request's head, so a
    pull request can rewrite the rules it is judged by.
  - At the advice cap a long PR body and risk can still cut the code
    context. The cut line says how to read it.
  - The end-to-end test proves the kernel lets slots overlap. It does not
    prove that a live backend spawns them in parallel.

## Considered options

- **Shards by line count.** Rejected: it cuts context, so a reviewer can
  miss what another shard holds.
- **Routing files to lanes by path class.** Rejected: a wrong class
  silently skips a lane.
- **The lead picks the depth in prose.** Rejected: the kernel could not
  check or cap it.
- **A dedicated integration slot for seams, or a third work `Kind` for
  shards.** Rejected: a special case that duplicates the reviewer nodes.
- **Shard waits (`--after`), so a shard reads another's findings.**
  Rejected: almost no plan used them, and they delayed `seams`.
- **Reviewers call `state` live per file.** Rejected: one tool call per
  file.
- **The lead logs findings from the hand-backs.** Rejected: it spends the
  lead's tokens and can drift from what was handed back.
- **Refuse the whole hand-back for one bad finding.** Rejected: one bad
  citation lost every finding of the attempt.
- **Read hooks as coverage proof.** Rejected: a subagent's hooks may not
  fire, and a shell read bypasses them. Coverage is the reviewer's claim.
- **A hook records `enough` for a child.** Rejected: the kernel decides it
  from its log, the first rung of the
  [logic ladder](../../.claude/rules/agents-logic-ladder.md).
