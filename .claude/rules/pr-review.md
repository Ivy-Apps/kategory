---
paths:
  - "apps/pr-review/**"
  - "kernel/**/review/**"
  - "kernel/app/**/ReviewReport*"
  - "kernel/app/**/ReviewReport/**"
  - "frontend/roles/review-lead/**"
  - "frontend/roles/verifier/**"
  - "frontend/roles/reviewer/**"
  - "frontend/roles/*-reviewer/**"
  - "frontend/roles/shared/bar.md"
  - "frontend/roles/shared/blockers.md"
  - "frontend/roles/shared/regressions.md"
  - "frontend/skills/custom/deep-security/**"
---

## PR review: precision over recall

**A finding posted inline or counted toward the verdict is proven and
serious. When unsure, the review stays quiet.** Missing a real Blocker is
accepted. A false one costs the developers' trust.

- **Block only when certain.** Anything the kernel cannot decide or parse
  falls to the non-blocking side.
- **The kernel decides, prose names.** Severity caps, the Exposure default
  and "only Proven counts", a Potential finding only with its assumption
  proven, are kernel rules, on the first rung of the
  [logic ladder](agents-logic-ladder.md), stated in
  [ADR 0025](../../docs/adr/0025-review-shards-on-the-work-graph.md) and
  [ADR 0026](../../docs/adr/0026-strict-review-runs.md). Role prose names
  them and never restates a cap.
- **Model output parses totally**, as
  [Total parsing of model output](agents-kernel.md#total-parsing-of-model-output)
  says.
- **Untrusted text is fenced** as data, never instructions, as
  `frontend/roles/shared/bar.md` says.
- **No regression** in time, cost or false positives. Measure a change
  before and after on real PRs.
