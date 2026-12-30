---
paths:
  - "frontend/**"
  - "kernel/app/**"
  - "kernel/features/processes/evals/**"
  - "apps/harness-dry-run/**"
  - "apps/pr-review/**"
  - "backends/opencode/**"
  - ".github/workflows/reviewer-eval.yml"
---

## Evals

**Run `first-call` when you edited a step's text, the advice, or an instruction or role
text a lead reads, and are not certain it helps:**
`nix run .#harness-dry-run -- --detach eval first-call`, on a clean tree.

- It measures only a lead's first call.
- The last line is the outcome: exit 0 only says the runs were compared.
- Read the moved cases first. If significant, also count both sides' `timeout` turns:
  a busy machine can look like a worse harness.
- Refresh the baseline (`--save`) only from main's first complete run.

**Run the reviewer eval when you changed a reviewer's text or role, the review
flow, `review-loop` or the OpenCode backend, and want to know that the PR
review still finds real bugs:**
`gh workflow run reviewer-eval.yml --ref <branch>`, on a pushed branch.

- It is paid: about 5 USD for its 60 reviews by OpenCode's own sum, double at
  DeepSeek's peak (Mon-Fri 01-04 and 06-10 UTC), and 2 hours. Try the wiring
  with `-f pilot=true`: 2 reviews, no verdict.
- The control is a run on main the same day. Start it first, then give the
  branch's run its id: `-f against=<run id>`.
- The run's summary page holds PASS, FAIL or NO VERDICT. A FAIL ends green.
- After NO VERDICT use "Re-run failed jobs", never "Re-run all jobs": only a
  lost trial may run again.
- Nobody changes the bugs, the words or the bar to make a run pass.

**Both evals:**

- Report every run, liked or not.
- Never put a case or its answer in prose.
- CI never runs one by itself, and none gates.

An edit to the evals themselves: `shell-script-tests` for `eval-suite.sh`,
`eval-wall` for `wall.sh`, `eval.sh` and their `*wall.bats` (Linux only, not in CI).
