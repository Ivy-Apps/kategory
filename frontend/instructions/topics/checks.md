## Checks

A full check (`just check`, the whole test suite) takes minutes. Spend it once.

- While iterating, run the narrowest check that covers the edit: one test, a
  typecheck, a single `nix build .#checks.<system>.<name>`.
- Never chain steps the full check already runs: no build, test or lint in
  front of a `just check` that runs them.
- An implementer, fixer or refactor pass runs targeted checks only: the lint,
  format and tests that cover its diff, unless the brief asks for the full
  check. The full check runs once, on the final state.
- Foreground Bash caps at 10 minutes. A check that may pass that runs under
  `timeout 590` and reruns on exit 124 if a rerun resumes it, since the wait
  guard blocks waiting on a log. If no rerun resumes it, a subagent hands back.

As a subagent:

- Run your checks in the foreground, anything long with `timeout: 600000`.
  Never start your own check in the background and poll it: a background
  task dies at your hand-back, and nothing wakes you to read it.
- Past about 60k tokens of context, never run a check expected over about 4
  minutes yourself. Your cache lasts 5 minutes, and rewriting a large context
  costs far more than a small one. If you changed files, commit, and push if
  the branch is pushed. Then hand back naming the check: your caller spawns a
  fresh `checker` to run it, and a failure goes to a fresh ci-fixer.
- Never wait on or poll CI or deploys: hand back, and your caller waits. A
  guard enforces it. A check you run yourself is still yours to wait for.
