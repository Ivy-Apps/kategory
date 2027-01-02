---
# Loaded in full, as the rule `.claude/rules/agents-vision.md` (a symlink to
# this file), when an agent reads a harness file. Holds every path of
# `.claude/rules/agents-logic-ladder.md`; the `agents-vision` flake check
# guards that.
paths:
  - "frontend/**"
  - "kernel/**"
  - "adapters/agents.nix"
  - "backends/**"
  - "adapters/claude-code.nix"
  - "docs/harness/**"
---

# Vision

Kategory exists so that an engineer can hand big software work to agent loops and trust the result.
It serves its author today, and engineers and companies that ship fast tomorrow.
It owns exactly one thing: running agent work as deterministic, resumable, observable flows.

Read before any agent design.
A fresh agent should predict the author's answer to a harness question from this page alone.
Paths are under `frontend/`, a `.hs` path is a kernel module's (`Run/Fold.hs` is in `kernel/run/`, `Facts/Review/...` in `kernel/features/facts/review/`), any other `kernel/...` path is from the repo root, ADRs under `docs/adr/`.
How it all works today: [`docs/harness/`](../docs/harness/README.md).
How the chief role should work: [chief's vision](skills/custom/chief/VISION.md).

This page walks the ladder the `/architect` skill uses, top-down (`skills/custom/architect/references/levels.md`): Idea, Principles, Design, Architecture, then Direction.
Design holds the Information flow level and the laws it obeys; it keeps its name for the links to it.
Requirements live in each task and Implementation in the code, so neither has a section here.
Providers and Scope close it.

## Idea

A harness-wrapper: it wraps an agent harness, Claude Code today, and runs each flow as a state machine.
The pitch, owned there: [`docs/harness/README.md`](../docs/harness/README.md#what-kategory-is).

North star: agentic engineering.
The user owns the idea, the principles and a high-level design, and gives a direction, often imprecise.
The harness splits a hard problem into small steps, enforces the process and composes the results.
The goal: swarms and loops run for days, and the project gets better step by step, never worse.
The 10x engineer interviews the user and researches until the direction is precise.
Once the plan is confirmed, the user lets go, and the harness moves the work from point A to point B through PRs, on its own.
The ideal path is the diagonal from A to B.
Real runs zigzag, because agents and users make mistakes.
The harness keeps agents on the path: the more of the flow the kernel decides, the fewer wrong turns, even for weaker models.
Yardstick: one very large task reaches B unattended, as an epic of N merged PRs, with no lost work and no silent stalls.

## Principles

What we care about.
*(law)*: it becomes an equation of the Design below.
*(guide)*: it steers choices only.
"The goal:" marks what the code does not hold yet.
Unranked, save the first: easy work through tools is the core principle, and the rest serve it.

- **Easy work through tools** *(guide)*: agents do their work well when we hand them the right tools and processes.
  We cannot control an agent; we control that it uses the right flows.
  The `state` kernel is the core tool; a new tool comes when it pays off.
  A command is made for the agent that uses it: forgiving input, output that fits, the next command ready to run.
  Every rule costs attention: add none we can skip.
  The kernel does a nice-to-have, or we leave it out.
  Example: `state next` tells an agent its next action, so it never works it out. (`App/Next.hs`)
- **The kernel does the heavy lifting** *(guide)*: the kernel counts, measures, splits and formats, so agents do not.
  The goal: it accepts whatever an agent can reasonably produce and never makes it hit an exact format or size.
  The detail: `.claude/rules/agents-kernel.md`, Total parsing of model output.
  Example: in a review finding, `path (line 12)` parses as well as `path:12`.
- **Stored means easy to get back** *(guide)*: an agent asks the kernel for what a run stored.
  The goal: it gets the core first, in a good format, and more in pages or by reference, on demand.
  The goal: "see how I did X" is one search and one short read.
  A query that is a clear win as code becomes a command.
  SQL stays open for every other question: agents are good at it, and it is flexible.
- **Small, deep API surface** *(guide)*: a tool has few commands, and each fits many tasks.
  We generalize until one command covers a family of uses, after the Unix file API, Haskell and category theory.
  A new command that repeats an old one is a duplicate.
  Example: `state record` takes every step's outcome through one command. (`App/Command.hs`)
- **Correct flows, nothing more** *(guide)*: the kernel guarantees deterministic execution and correct flows.
  The kernel blocks only what it is certain must be blocked, so legitimate work always runs: a force push of a rebased branch, an `rm -rf` the task needs.
  Example: past agent-added hooks that restricted `git push` and merges hurt and protected nothing.
- **Promise only what we enforce** *(guide)*: our laws bind the run's log, not what an agent does between two `state` calls.
  The user trusts code nobody reads through the project's setup: its architecture rules, tests and CI.
  How to trust it fully is unsolved.
- **Small steps that compose** *(guide)*: one agent, one role, one small job.
  A small context is fast and cheap and leaves less room for mistakes.
  Like small functions, the steps compose into the solution of a hard problem.
  A lead plans and orchestrates, and its workers do the focused work.
  More single-responsibility steps give better quality, even on weaker models.
  The goal: a cheaper model can do each step well.
  The goal: a worker carries only the blocks its role class uses.
  No Glossary in workers.
  Example: a researcher only finds facts, and an implementer builds one slice. (`flows/steps.nix`)
- **Separation of concerns** *(guide)*: the kernel decides, hooks see the moment, prose holds judgment, and each rule lives in one place.
  Example: the next action is kernel code, never a sentence in a skill. (`.claude/rules/agents-logic-ladder.md`)
- **Judgment in a box** *(guide)*: code owns everything around a judgment: order, input, tools and budget, and it turns the answer into its stored shape.
  The judgment stays with the agent: taste and judgment live in prose, where the model weighs each case.
  We never claim a judgment is proven.
  Example: code checks that a verifier's quote is on the line it cites and that a finding ends with a decision; an agent says if it is a bug.
  PR reviews do this today.
  The goal: the engineer's re-review does too.
  Example: how to plan well is the engineer skill's prose; `state override` is the escape hatch, except in a strict review run. (`skills/custom/engineer/SKILL.md`)
- **Text first, code once understood** *(guide)*: a new idea starts as text, the fastest way to test it, and moves to code as soon as we understand it.
  The gaps and the log show what to refuse next, so the harness grows stricter over time, as the PR review pipeline did.
  Before the first release, speed is worth some blockers: we block only what we know is wrong, and gaps and escape hatches correct our mistakes.
  Which form a rule takes, first match wins:
  1. Still changing, or two rules disagree: text.
  2. Needs taste: text. Code checks only its shape.
  3. A command does it, or a printed fact is enough: do that, and stop.
  4. A valid case could fail it: warn, and log what it would have refused.
     No valid case hit it: refuse.
     Valid cases keep hitting it: make it text again.
  5. Else refuse, and name the legal way on.
     The kernel's own record can be stale, so check the source before you refuse.
- **Programs over prose** *(guide)*: a mechanical step becomes a program the agent calls.
  A repo's setup is part of quality: CI, tooling, tests and agent rules.
  Templates give popular stacks such a setup, and the harness's own repo has an excellent one.
  Example: `ctx diff` replaced hand-typed diff reads, and a CI link check replaced reviewers reading links. (ADR 0013)
- **Haskell first** *(guide)*: new code is Haskell in the kernel, unless that is much more complex.
  Haskell is reliable, elegant and close to category theory and math, and it shows far fewer bugs than our Python.
  Only Claude-Code-specific glue may be Python.
  The rule for programs: `.claude/rules/languages.md`.
- **Hooks make the agent deterministic** *(guide)*: the client fires a hook at moments only it sees, a tool call before it runs, a spawn, a hand-back, and the hook calls our lawful, tested code, whether or not the model remembers to.
  Guarantees rest only on the hooks that fire reliably: PreToolUse, SessionStart and Stop.
  Every other hook is best effort, so prose names the fallback.
  Example: the `state-spawn` hook records each spawn. (`kernel/hooks.nix`, ADR 0016)
- **A missed hook never blocks** *(law)*: a hook blocks or gates work only when it provably fires; a best-effort hook that misfires or never fires must not block an agent or strand a run.
  Where a hook is best effort, the instructions say so and name the fallback: the lead records what the hook did not.
  The hook's record and the lead's are the same event, so recording twice equals recording once.
  One carve-out: a review run a user starts is strict and closes override, void, hand spawns and piped hand-backs; there a missed hook costs a respawn, never a pipe. Child reviews keep every fallback (ADR 0026).
  Example: when `state next` does not count a spawned worker as running, the lead runs `state record <step>.spawned`. (`.claude/rules/agents-logic-ladder.md`)
- **The user's attention goes to direction** *(guide)*: context size, saving notes, handovers and telling agents what merged are the harness's job.
  An agent the user has to remind is a gap.
  The user explains a thing once: this page and the repo's rules hold it, and the user changes them only when a decision or the focus changes.
  An agent that needs it explained again found a gap in the page.
  What the user fears most is a code base that slowly degrades; speed never buys that.
- **A handover carries the core** *(guide)*: a long run moves to a fresh agent through a kernel handover, the only way it outlives a context window.
  Agents record important facts while they work, by design and by process.
  Asked to hand over, an agent fills the last gaps, and the kernel refuses an incomplete handover.
  The leaving agent marks the core, which is printed; useful items are listed with the command that loads each, and the archive is a count.
  This is by design, and is no vendor compaction.
  A successor starts small and focused and loads big files on demand; a handover never fills most of its context.
  The goal: the kernel serves the packet in parts that each fit one output, so nothing is cut, and a chain of handovers does not grow the start context.
  Example: a handover that lacks the run's goal or plan is refused. (`App/Resume.hs`)
- **A limit never kills a run** *(law)*: a vendor limit pauses a run, never ends it: every pause ends in a resume or a handover.
  A vendor limit is the context window, which our context guard watches, or a 5-hour or weekly usage limit.
  The goal: at the guard the lead starts nothing new, lets in-flight work finish and records a handover; a successor then resumes from it in fresh context.
  The goal: a usage limit waits for its reset, then the run resumes the same way.
  A Fuel cap is not a vendor limit: it still ends the run or asks the user (Every loop is bounded, but a talk the user drives).
- **Sufficient, then necessary, context** *(guide)*: an agent gets all the high-value context that applies to its task, and nothing of zero value.
  In doubt, give a role more.
  Only a rarely needed piece is a reference to load on demand, because a weak model may never load it.
  Context is chosen by ROI: a built-in for a tool or a platform the task never touches costs tokens and gives nothing.
  Instructions are small fragments that compose, so a role is built from the pieces its job needs.
  Split a fragment when two roles need different parts of it, never ahead of that.
  Every role that writes or reviews code gets the code rules, and the researcher, which only finds facts, does not.
  The goal: the kernel adds a reference itself when it can tell it is needed, logs what agents load, and we trim by that.
  The goal: a committed snapshot pins the exact context the build gives each role and lead.
  A change to it is then a visible diff, never an accident, and one command prints the full text for a person to read.
  The goal: loading is lazy but deterministic, so the same task loads the same context.
  The goal: we own the mechanism, agent- and vendor-agnostic and reliable, and it reads the setups repos already have (Claude rules, Cursor rules, `AGENTS.md`).
  Its exact design is open; today the mechanism is Claude Code's native rules.
  Example: this page loads only when an agent reads a harness file (`.claude/rules/agents-vision.md`).
- **Built-ins are opt-in** *(guide)*: a vendor built-in reaches an agent only when the harness uses it.
  We remove the rest by documented settings, never by hacks.
  The goal: Claude Code's artifacts are off, by `enableArtifact: false`.
- **Clear output first** *(guide)*: `state` prints the most informative, easiest-to-understand text, clear even to smaller, cheaper agents; within that, the context stays small.
  Example: an advice's first line is the action, and each indented line is one fact in words, never a bare code. (`App/Next.hs`)
- **Three resources** *(guide)*: a flow spends tokens and time to buy quality, and the goal is to measure all three.
  Today we measure the time per step and the tokens per subagent span, cache reads and cache writes among them (OpenTelemetry GenAI's `cache_read` and `cache_write`); a cache miss is expensive.
  The goal: tokens are measured per request and tied to run, role, step, model and effort.
  The goal: two sources, the more reliable wins per request, and an estimate is marked as one.
  Tokens: the goal is to see where the context went in each step.
  Time: from the request to a PR ready for review, minus the time the run waits on the user.
  Quality: the user's verdict, a score from 1 to 10 plus optional free text.
  The goal: the harness asks for it once a PR is ready for review and stores it with its tokens and time.
  The verdicts feed the harness's future self-improvement.
  Review-finding counts are not quality: agents should find and fix findings, and the count depends on the work.
  A flow change aims for the same quality or better at a lower cost.
  A change whose effect is uncertain is an experiment: a dry run, the harness run unmerged, or merge, test and revert.
  A change meant to raise quality stays unless evals or the user's verdict show it worse without a good reason.
- **Measure a change to prose** *(guide)*: the goal: evals compare a change with a baseline on main and measure task success, not only that the process ended.
  The goal: an agent runs them on demand, when it is not certain that a change helps, only for the parts it touches and on a cheap model.
  What exists now: `nix run .#harness-dry-run -- eval first-call` measures a lead's first call.
  Evals are a tool for confidence, never a gate.
  A clear win should show, a neutral result is fine, and a drop larger than the noise needs a good reason.
- **A cut never lowers quality** *(guide)*: a cut to tokens or time ships only when it is certain not to lower quality; an uncertain one is measured first.
- **Speed over quota** *(guide)*: a confirmed run takes the fastest efficient path from A to B and ignores quota.
  Running out of quota is the user's call.
  The goal: it runs independent tasks in parallel from the dependency graph, at most 10 engineers at once.
- **Ask, never guess** *(guide)*: before the plan is confirmed, an open decision goes to the user, never to a guess.
  Planning is always driven: an interview and a plan the user confirms.
  Before the plan is confirmed, an agent takes over a decision only on a clear win, since a repeated question beats a wrong decision.
  An exception: a small question of an agent chief started may take chief's proven answer, a real quote and an agreeing second opinion.
  Another: chief decides what a permission of the user in force covers, a plan confirm included. A second opinion there is advice, never a gate. (ADR 0031)
- **Never block after confirm** *(guide)*: after the plan is confirmed, the run decides alone.
  The goal: it logs each decision.
  It is one simple rule, easy for a weak model to follow.
  The goal: work outside the scope becomes a follow-up issue.
  A dangerous decision is still made: an irreversible data or stored-format change, auth, secrets or a deploy.
  The goal: it is flagged IMPORTANT, in bold in its PR body.
  It never blocks a merge.
  The goal: the end report lists all decisions, IMPORTANT first.
  The user may check in and correct a decision; nobody has to watch.
  A Fuel cap still applies (Every loop is bounded, but a talk the user drives).
- **House rules first** *(guide)*: in a foreign repo, its written rules win over ours on each point they cover, and security and data safety never yield.
  Where the repo is silent, unclear or unset, our engineering rules apply, and the harness suggests the missing setup.
  A consistent, well-thought unwritten pattern fills only the gaps ours leave and never overrides ours; on such a clash an agent that can ask asks, else it follows ours and logs it.
  The one statement of the rule: `instructions/agent.md`, Repo rules.
  Our PR format maps onto the repo's PR template.
  Success in a foreign repo: its reviewers like the PR, without it mimicking past PRs.
- **Observable by design** *(guide)*: we store our own focused log of questions, answers and events, and it serves the law "A run is observable".
  The goal: everything that matters in a run is a record: each question, answer, decision, fact, refusal, gap, step, spawn and token.
  That is why agents work through the kernel.
  The user can let go because they can look at any time.
  The goal: they see every decision made without them, by whom and why.
  The PR's list comes from those records.
  The goal: what a guard or a permission check blocked is recorded too.
  Tokens are the record: no price is stored, as anyone can derive one from them.
  The goal: a finished run answers a fixed list of questions from its log alone, better than the harnesses we wrap, and we publish the result with the questions we lose.
  For timelines, dashboards and alerts we rely on standard tools.
  Example: `state report` reads the run's events. (`Engine/Store/Query.hs`)
- **The harness improves from its own log** *(guide)*: agents report gaps: what blocked them, slowed them down or was too strict.
  The goal: the kernel ranks them in a short report, chief turns the top ones into issues, and a rule that keeps blocking good work is loosened.
  The goal: the log also shows whether the code base gets better or worse.
- **A run is its log** *(law)*: what a run knows is a pure fold over its events, so the same log gives the same state.
  So the next action is a function of the log and the facts read at that moment.
  Replay rebuilds and inspects a run with maximum reproducibility and shows its bottlenecks.
  Example: a fresh agent of any role resumes a run from the store alone. (`Run/Fold.hs`, ADR 0014)
- **A run is observable** *(law)*: every run logs enough events to tell roughly what happened and where the bottlenecks were.
  An observation-only event is part of the log and folds to a no-op: it never changes what the run knows.
  Example: an agent's error, a session's end, a watchdog wait and a wake decision are observations. (`Processes/Hooks/Data/Stored/Observation.hs`)
- **Every loop is bounded, but a talk the user drives** *(law)*: between overrides, every other loop has a budget or a cap, and past it the run ends or asks the user. Such a talk, as the architect's, can go round by explaining or delivering, which no cap counts.
  An override out of a loop, or the user's yes to more, grants a fresh budget.
  Example: "Researchers: 5 of 30 used". (`Engine/Graph/Meter.hs`)
- **Fuel is the only dial** *(law)*: each Fuel level's steps and caps are kernel data, and a Fuel level is an intentional choice, respected as is.
  The goal: no prose rule or exception changes how long a flow runs, so no step is skipped because a task looks trivial, and Low runs the same short line on any task, sensitive or not.
  Example: when each Fuel level may skip a step is a `SkipWhen` value in the kernel, and the kernel records every skip itself. (`Shared/Stored/Fuel.hs`, `App/Next.hs`)
- **Flows compose lawfully** *(law)*: flows are terms built from small flows, and every rule of the algebra has a test.
  Example: the engineer flow is six blocks in series. (ADR 0020, `Flows/Engineer/Logic/Flow.hs`)
- **Authority is code** *(law)*: who answers each kind of question is a table in the kernel, not a sentence in a prompt.
  Example: a worker's Design question climbs to its lead. (`Facts/Questions/Logic/Authority.hs`)
- **Nothing waits silently** *(law)*: every wait is named, and a loop that repeats itself becomes a question.
  Example: `state next` prints `AWAIT ci <PR>`. (`App/Next.hs`)
- **No agent stays stuck** *(law)*: a lead that falls silent is woken within 30 minutes and runs `state next`.
  The goal: it then continues or hands over to a successor, and the same timer keeps the 1-hour prompt cache warm.
  A wake with nothing to do is a no-op, so a healthy run never notices it.
  It covers a stalled worker and a CI event that never arrives.

## Design

Category first: name the objects, the arrows and the laws (ADR 0018, ADR 0020).
The concepts live in `Engine/Graph/`; agents use them through `state`.

```text
agent, hooks ──append──► Log ──fold──► RunState ──advise──► next action
```

**Properties, as laws.**
Each is an equation or rule the information flow obeys, gives a principle above, and has a test.
They hold whatever model drives the flow: a cheaper model lowers only the quality of the judgment steps, never these.

| Property | Law | Gives | Where |
|---|---|---|---|
| Replayable | `fold s (a ++ b) = fold (fold s a) b` | a run is its log | `Run/Fold.hs` |
| Resumable | the next action is a function of the log and the facts read at that moment | a run is its log | `App/Resume.hs`, `state handover` |
| Observable | an observation folds to a no-op in any run state: `fold s [Observed o] = s` | a run is observable | `Run/Fold.hs`, `kernel/run/tests/Run/FoldSpec.hs` |
| Bounded | every loop but a talk the user drives is bounded between overrides: every cap the kernel counts refuses the spend past it; a higher Fuel never allows less | every loop is bounded, but a talk the user drives | `Engine/Graph/Meter.hs`, `kernel/shared/tests/Shared/Stored/FuelSpec.hs` |
| Fuel is the only dial | at every skip state, in every flow, at every Fuel, the kernel records `run` or `skip` itself; no agent picks | Fuel is the only dial | `kernel/app/tests/App/NextSpec.hs` `fuel_is_the_only_dial`, `kernel/app/tests/App/Shell/MainSpec.hs` "leaves no skip to the agent" |
| Lawful composition | `Id :> f = f = f :> Id`; `Loop n f = Catch (f :> Loop n f)` | flows compose lawfully | `kernel/app/tests/App/CategoryLawsSpec.hs` |
| Authority as code | `authority :: Rung -> Kind -> Rule`, total | authority is code | `Facts/Questions/Logic/Authority.hs` |
| Nothing waits silently | every state has an edge out; the same problems two rounds running become a question | nothing waits silently | `Engine/Graph/Graph.hs`, `Run/Fold.hs`, `hooks/guards/wait-guard/` |

## Architecture

- The logic ladder (`.claude/rules/agents-logic-ladder.md`), drawn as the reliability pyramid ([`docs/harness/README.md`](../docs/harness/README.md)): four rungs, pure kernel, effect shell, hooks and prose.
  Each rung up is more deterministic and more testable.
  The kernel is the source of truth, hooks are thin adapters, prose only encourages.
- Above the ladder sits each project's own CI (`just check`, tests, lint): the last gate, outside the harness.
- The hooks gate a lead's work until it runs `state init`, so every lead knows `state` and is pushed to use it (`App/Route.hs`).
- The kernel's layers, data flow, tech stack and decisions: [`docs/harness/ARCHITECTURE.md`](../docs/harness/ARCHITECTURE.md).

## Direction

Rule of thumb: the more agents run on `state` and the kernel, the more deterministic the flows.

- Today: fixed flows, and that is good.
  `/engineer`, `/10x-engineer` and `/architect` do their jobs well (`Flows/Engineer/Logic/Flow.hs`, `Flows/Tenx/Logic/Flow.hs`, `Flows/Architect/Logic/Flow.hs`) and stay fixed.
- `/engineer` is the recommended entry for one task.
- Goal: the PR review pipeline (`pr-review` in CI) reviews PRs for human engineers and earns their trust.
  Reliable first, then fast and cheap, then trusted.
  It never loses a finding inside the PR's diff: each one that reached triage ends on the PR, inline where it can, whatever GitHub's limits and whether or not the run finished.
  One outside the diff stays in the run log ([ADR 0025](../docs/adr/0025-review-shards-on-the-work-graph.md)).
  It always halts with a posted verdict, and a run that never reached its terminal state says `Incomplete`.
  Precision over recall: only proven, serious findings post inline or count toward the verdict.
  A fresh verifier checks each against the code.
  Missing a real Blocker is accepted; a false one costs the developers' trust.
  Anything the kernel cannot decide or parse falls to the non-blocking side.
  It never approves a PR.
  The pipeline runs on Fuel Balanced with DeepSeek flash models, and a normal PR takes under 20 minutes, the Nix build aside.
  It costs about $0.30-0.50 at DeepSeek off-peak prices, a bigger PR up to $1 and a very large one at most $2.
  Agents only judge; programs filter noise and place, split, pace and fit the comments, within GitHub's rate limits.
- Roadmap: the goal is these six steps.
  The order decides which goes first when two compete; steps may overlap and run in parallel.
  Kernel work here builds on the new architecture of issue 249.
  1. **Small wins**: a snapshot of every role's context, then the right context per role (issue 256).
     The handover packet in parts, an easy way to find and read past runs, and cheap checks before CI.
  2. **Measure**: evals with a baseline on main.
     A complete log: decisions, blocked actions, the step each token was spent in.
  3. **Formalize**: re-review as a flow, references the kernel hands over, coverage per reviewer and a model per role.
     Until then frontier models only: long flows make them slow and expensive, and that is the cost of robustness now.
     Then cheap, fast models on the steps that are safe for them.
     An experiment runs cheap models everywhere, judged by the user's verdicts.
     Then a library of flows, one per use case that proved itself.
     Agents choose between flows and compose them to do arbitrary tasks.
  4. **Get stricter**: an end for an agent that keeps failing, budgets that never reset, turn caps with a graceful drain, and hooks that hold when they crash.
     That last one changes the law "A missed hook never blocks" and ADR 0016, so it starts in strict runs only.
  5. **Run for days**: one very large task runs unattended from A to B, handed over with confidence.
     Graceful self-resume, no agent stuck over 30 min, its progress and decisions visible in `state`.
     Work that starts itself, within a permission the user gave, and a chief that is restarted.
     The user still approves every PR.
     End goal: a cheap, fast model drives the flows and reaches the quality of a top model, because each flow hands it very small jobs in the right order and the right tools.
  6. **Prove**: a small readable spec, and formal proofs for the category theory community.
- Audience, in order.
  Next: the harness moves to its own public repo, for free CI and an easy beta; a private repo only once there are real customers.
  Then: it proves its need, with ten engineers who depend on it.
  Then: Kategory becomes a product for engineers and companies that ship fast: packaging, delivery, marketing and support for any repo.
  Then: a paid kernel, licensed through a licensing server.
- Far future: the kernel and its Haskell flow code become a library, so a company builds its own roles and flows, such as its own engineer or a PR review pipeline.
  Code is written generically for that, and names no company.

## Providers

- Claude Code is tier 0: the main harness and the first to get each feature.
- Goal: any provider can drive a flow.
  The kernel and hooks are vendor-free; each agent tool is a thin backend (ADR 0011).
- Any model for any role. The goal: a role's model is a setting, from any provider.
- Today's backends: Claude Code (`../backends/claude-code`) and OpenCode (`../backends/opencode`).
  Others follow when they pay off.
- A vendor-specific feature is fine when it pays off.
  Example: trimming Claude Code's built-ins (`--system-prompt`, `--tools`) is a high-risk experiment worth trying with heavy probing.
- Security for a product: a good Claude Code or OpenCode configuration first; our own security system only for gaps they leave that are unsupported or mission critical.

## Scope

Kategory is built for this repository and its author first, and usable by anyone with Nix (`claude-kategory`, `opencode-kategory`).

- Not a sandbox.
  Security is the job of the OS sandbox and the owner's own setup.
  Hooks enforce the flow best effort, and `state override` is the escape hatch, except in a review run a user starts (ADR 0026).
  The flows give the agent the flexibility it needs to do its job well, and no more.
- Not our own agent loop: we wrap existing harnesses (see [Providers](#providers)).
  Our own loop is a huge undertaking, loses what the wrapped harness gives, and leaves subscription plans, which work only through the vendor's harness; API pricing would kill the product.
  Only a strong reason with a financial case reopens this.
- No compaction.
  We turn vendor compaction off, or push its threshold to the limit.
  Claude Code's automatic compaction is off, and manual `/compact` stays; OpenCode's compaction is not configured yet.
- No step re-runs.
  Re-running a step with another model is a far-future maybe.
- No transcripts.
  They stay with the wrapped harness: they are too long for an agent to analyze and may hold secrets or personal data.
- Not removing judgment.
- No 100-command `state` and no duplicate commands.

A change aligns when it makes a flow more deterministic, resumable or observable, gives a rule the form the five-step test picks, raises quality or spends fewer tokens or less time at the same quality, by evals or the user's verdict, or keeps the user in control of every decision.
A change should be resisted when it blocks legitimate work, hardens a rule nobody understands yet, compacts or drops context the run needs, stores transcripts, adds a command a general one already covers, loads context that is surely of zero value, builds our own agent loop, or guesses where it should ask.
