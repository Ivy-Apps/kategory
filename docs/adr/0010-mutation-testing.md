# Mutation testing lists the changed lines no test protects

## Context

A passing test suite says the code ran, not that a test would notice it
breaking. Mutation testing changes the code one small edit at a time (a
mutant) and runs the tests: a mutant no test fails on is a line nobody checks.
A full run takes minutes.

## Decision

| Command | Mutates |
|---|---|
| `just mutation-diff [base]` | The lines added or edited since the merge-base with `base` (default `origin/main`) |
| `just mutation` | Everything in scope |

- Both write `.mutation/mutation-diff.json` (schema 1 of the shared contract)
  and `.mutation/mutation-diff.md`, print the markdown and end with the JSON's
  path. Tool output goes to `.mutation/mutation.log`. Only survived, uncovered
  and timed out mutants are listed.
- The exit code is nonzero only when the run itself fails, so a survivor is
  never a failure.
- Python runs on mutmut: the modules under `[python.modules]` in the
  repository's `mutation-targets.toml`, the ones whose tests import them. A
  diff runs only the top-level functions and methods holding a changed line,
  selected by mutmut's name glob (`<module>.x_<function>__mutmut_*`). A Python
  mutant's `operator` is mutmut's mutant id; `mutmut show <id>`, from
  `.mutation/python`, prints its diff.
- TypeScript runs on Stryker: the files `[typescript]` names, here
  `kit/index.ts` and `wallet/index.ts` under `programs/playwright`. A table
  without `[typescript]` runs no Stryker.
- It is advisory. No `checks` derivation runs it, nor do `just check`, `just
  quick-check` or `nix flake check`.
- `mutation.yml` runs it in CI and fails nothing on a pull request. A PR runs
  `just mutation-diff` against its own base branch, so a stacked PR diffs
  against its parent. The weekly and manual runs are full, and fail when the
  run does.
- A PR gets one comment, updated on each push. A separate job holding only
  `pull-requests: write` renders it from the JSON, never from PR-built
  markdown. It skips forks and Dependabot. The artifact `mutation-diff` holds
  both files uncut, and the comment gives its `gh run download` line.

## Consequences

- Haskell, shell and Nix are not mutated.
- Code its tests reach only through a subprocess, such as the guards and the
  statusline, shows as uncovered: no mutant there can be killed. So
  `analyze.py`'s tests call its `main(argv)` in-process.
- mutmut mutates no module-level code, nested function or method of a nested
  class, so a change there selects nothing.
- A diff touching only functions mutmut finds no mutant in fails the run, as
  mutmut rejects a selection that matches nothing. Rare, and left so.
- Deleted lines and test-only diffs are not assessed, and the report says so.
