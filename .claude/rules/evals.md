---
paths:
  - "frontend/**"
  - "kernel/app/**"
  - "kernel/features/processes/evals/**"
  - "apps/harness-dry-run/**"
---

## Evals

**Run one when you edited a step's text, the advice, or an instruction or role
text a lead reads, and are not certain it helps:**
`nix run .#harness-dry-run -- --detach eval first-call`, on a clean tree.

- It measures only a lead's first call, no reviewer's text (issue 304).
- The last line is the outcome: exit 0 only says the runs were compared.
- Read the moved cases first. If significant, also count both sides' `timeout` turns:
  a busy machine can look like a worse harness.
- Report every run, liked or not.
- Refresh the baseline (`--save`) only from main's first complete run.
- Never put a case or its answer in prose.
- CI never runs one.

An edit to the evals themselves: `shell-script-tests` for `eval-suite.sh`,
`eval-wall` for `wall.sh`, `eval.sh` and their `*wall.bats` (Linux only, not in CI).
