# The agent flows follow a category model, checked by a Haskell `state`

## Context

The agent flows (engineer, 10x, architect, upgrader and the review run)
must stay correct as they grow. A flow wired wrong should fail at compile
time, not in a user's run. Every rule should be a law with a test. ADR
0020 is the flow core and its effects, ADR 0014 how a run is kept.
`docs/harness/CATEGORY-THEORY.md` explains the model at length:
[the categories](../harness/CATEGORY-THEORY.md#the-categories) and
[the maps](../harness/CATEGORY-THEORY.md#the-maps) between them.

## Decision

- **One model.** Small typed steps compose into flows; roles are named
  flows; one Fuel knob tunes them; every rule is a law with a test.
- **Steps are typed and come in layers.** Gather, Plan, Build, Review,
  ReviewRun, Ship, Ticket, Fan, Pick and Fuel each have a closed step kind,
  a singleton and a `Sig` per step. A step's `Outcome s leg` is tied to that
  step and the leg it leaves by, so an outcome of the wrong step is a
  compile error. `Layer` in `Run/Catalog.hs` is the GADT of the
  layers, and the fold matches it exhaustively.
- **The table is cross-checked.** `frontend/flows/steps.nix` names each step's
  runner and flows; the kernel's layers state its types. `parseSteps`
  refuses a step without a row, a row for no step, a wire name used twice
  and an outcome no layer reads.
- **Roles are named flows with a rung.** `Run/Role.hs` maps each
  `FlowName` (`Shared/Stored/FlowName.hs`) to its role: the wire name, the flow it
  leads and its rung (`Worker`, `Lead`, `ReviewLead`, `Orchestrator` or
  `User`). Who answers a question is keyed by rung. A worker role
  (researcher, implementer, fixer) leads no flow.
- **Delegation is a handler, not a mode.** A flow never branches on who
  runs it (law Principal-blind). A question goes to the parent run, which
  rules or forwards it; with no parent it reaches the user. A child run's
  lead rules a `Design` or `Scope` question that its confirmed plan or
  brief settles, and names the event that settles it. A role may
  raise a question to `Security`, never lower it (law Ceiling).
- **One Fuel knob.** `Low`, `Balanced` or `Max`, recorded once per run as
  `fuel.set`: the user's, or a 10x picks each child's. Fuel picks which
  optional steps a run may skip, each meter's limit and the full-review
  areas. It never rewires a flow. Every run ends merge-ready.
- **Fuel and the changed lines decide a skip.** Low is a short fixed
  line: it skips `derisk` (so no skeptic), `refine`, the refactor and the
  PR body's `polish` (`visual`, `simplify_pr`), on any task, sensitive or
  not. Balanced skips the refactor at 100 changed lines or fewer; Max
  skips nothing. The kernel records each skip itself. No judgement of the
  task's kind skips a step.
- **A worker only stops; its lead triages.** A worker that meets a
  question the repo, brief and plan do not settle commits, pushes and hands
  back `NEEDS_DECISION`. The lead holds the goals and the user's answers,
  so it rules or forwards it with `state ask`. In a fleet run an open
  question stops chief's timer, so it lists each such hand-back beside its
  step until chief closes it with `state void <seq>`.
- **Only leads spawn.** The lead spawns every worker; the review-lead
  spawns its reviewers. Implementers and fixers spawn nobody.
- **One plan text, passed by path.** The plan exists once, as a file. Each
  plan decision is a requirement every review checks.
- **The review loop.** A child review run judges the diff; then pick, fix
  and re-review, until a pick is final, a re-review is clean, or the
  re-review cap is spent. A Not met verdict is always fixed. Then
  `describe` writes the PR body, and above Low `visual` and `simplify_pr`
  polish it.
- **Hand-over is a ready PR on green CI.** A PR into an epic's branch is
  handed over ready without waiting for its CI: the kernel records
  `await_ci.deferred`, and the CI of the epic's own PR decides.
- **Every law is a test.** A law names its test, or says Assumed and why:
  [Laws and tests](../harness/CATEGORY-THEORY.md#laws-and-tests).
- **Haskell for the kernel.** Typed steps and flow terms turn wrong gluing
  into compile errors, and a sum type for the question kind makes the
  authority table exhaustive. The kernel tracks paths and routes
  questions; it never runs a step or calls a model.
- **An `effectful` shell.** Every IO action of `state` and `state-hook` is
  an effect, one per file with its IO interpreter, such as
  `kernel/shared/Shared/Effects/Git.hs`. Tests run the same shell on
  in-memory doubles, in the `Testlib/Doubles/` of the folder that owns the
  effect. The folders and what may import what are in
  `.claude/rules/kernel-architecture.md`.
- **Built from this repo's pins.** `kernel/` uses the pinned
  `pkgs.haskellPackages` through a hand-written derivation: no second
  nixpkgs or GHC, which the cache guard refuses, and no `callCabal2nix`, an
  import from derivation ([ADR 0009](0009-tech-checks.md)).

## Consequences

- `haskell-tests`, `haskell-e2e` and `haskell-lint` (hlint and fourmolu)
  are tech checks in the CI `tech` matrix.
- The skills' states and Fuel tables render from the kernel, and
  `checks.agents` keeps the pasted copies equal (`kernel/rendered.nix`).
- A new step, layer, branch or role follows the recipe in
  `.claude/rules/kernel-architecture.md`; the compiler and `parseSteps` name
  what is missing.

## Considered options

- **Python for `state`.** Rejected: the laws stay runtime tests, and a
  flow wired wrong is found by a run, not by the compiler.
- **haskell-template as a flake input.** Rejected: it pins another nixpkgs
  channel and its own GHC.
- **`crem` for the state machines.** Rejected: not extensible with this
  model's operations.
- **Two knobs, a quality mode and a task size.** Rejected for one Fuel:
  the size judgment only unlocks Low's skips, inside the level.
- **A QA gate before ready.** Rejected: it held a green PR on a question
  the user can answer later.
