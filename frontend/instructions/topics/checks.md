## Checks

A full check (`just check`, the whole test suite) takes minutes. Spend it
once, on the final state.

- While iterating, run the narrowest check that covers the edit: one test, a
  typecheck, a single `nix build .#checks.<system>.<name>`.
- Never chain steps the full check already runs: no build, test or lint in
  front of a `just check` that runs them.
- An implementer, fixer or refactor pass runs targeted checks only: the lint,
  format and tests that cover its diff, unless the brief asks for the full
  check.
- Foreground Bash caps at 10 minutes. A check that may pass that runs with
  `timeout: 600000` on the call and `timeout 590` in the command, and reruns
  on exit 124 if a rerun resumes it. If none does, a subagent hands back.

As a subagent:

- Run your checks in the foreground, anything long with both timeouts. Never
  start one in the background or poll one.
- If one still moves to the background, its result names your case:
  - "terminated when you give your final response" (you run in the
    foreground), or any headless run: it stops with your run, at the latest
    with the headless run. Never end your turn to wait for it. Stop it, then
    rerun it with both timeouts or hand back naming the check.
  - "You will be notified" in an interactive session (you run in the
    background): it runs on after your turn, and its end notifies you. With
    nothing else to do, end your turn without handing back. Never restart it.
- Past about 60k tokens of context, never run a check expected over about 4
  minutes yourself: rewriting a large context after the 5-minute cache costs
  far more. If you changed files, commit, and push if the branch is pushed.
  Then hand back naming the check: a fresh `checker` runs it, and a fresh
  ci-fixer takes a failure.
- Never wait on or poll CI or deploys: hand back, and your caller waits. A
  guard enforces it.
