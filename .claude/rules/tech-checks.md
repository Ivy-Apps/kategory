---
paths:
  - "frontend/**"
  - "backends/**"
  - "apps/**"
  - "tools/**"
  - "kernel/**"
  - "modules/**"
  - "shells/**"
  - "Justfile"
  - ".github/**"
  - "docs/adr/0009-*"
---

## Tech checks

The ladder's `x86_64-linux` is the box and what a pull request builds. CI builds
`aarch64-linux` on main, and on a pull request only when `flake.lock` or
`check.yml` changed.

`nix develop -c just tech <name>` evaluates no host. `shell` and `python` take 3 to 10
minutes. For a lint alone build `.#checks.<system>.shell-lint` or `python-lint`, and for
one bats suite run `just bats-repeat <file> 1`. `<name>` is `shell`
for a `.sh`, a `.bats`, a recipe or a workflow, `python` for a script (ruff,
basedpyright and pytest: a test is `test_<name>.py` beside `<name>.py`, keeping the
name literal, such as `test_read-guard.py`). It builds every `<name>-*` flake check
for this system. It prints `All good (N)` and exits 0, or
the failures verbatim and exits nonzero, so never pipe it through `grep`, and
never run its tools by hand before it. A name with no checks fails. It sees only
files git tracks, so `git add -N` a new file first.
`just tech rest` is slower: it builds every check no other technology in
`check.yml`'s matrix takes but `eval-wall`, runs lint, architecture and format, and evaluates
all systems.

A lint, type or test check for a technology rather than a program is
`<tech>-<kind>` in `tools/tech-checks/`, such as `shell-lint`; a new
`<tech>` also joins the `tech` matrix in `check.yml`, whose `rest` row must
stay. See `docs/adr/0009-tech-checks.md`.

`just tech haskell` and the faster Haskell runners: `.claude/rules/haskell.md`.
Which language a new program uses: `.claude/rules/languages.md`.

A script uses `writeShellApplication` from `tools/shell-check`, never
`pkgs.writeShellApplication`.
A just recipe has no `{{ }}` on a sudo line: use an exported parameter.
A `.sh` spliced into a script opens with a `# shellcheck shell=bash` directive,
which `fragment` in `tools/shell-check` cuts on assembly: mid-script it
would silence the next function.
A just recipe over 30 lines moves to a `.sh`. A shell string in Nix over 5 lines
moves to a `.sh` read in with `readFile` or `fragment`. `shell-limits` enforces
both.

A new script needs its test, or `just architecture` fails: `<name>.py` needs
`test_<name>.py`, `<name>.sh` needs `<name>.bats`, `<name>.ts` needs
`<name>.test.ts`, all beside it. The rules are `deslop/rules/tests.yaml`. To
exempt a script, name the suite that covers it in a rule there, or add it to a
commented exclude group, never the baseline. A `.bats` needs no wiring:
`shell-script-tests` finds it, and `tools/shell-check/test_helper.bash`
holds what those suites share. A suite that needs a program that check lacks
runs in its own part's check: name its folder, or the file (`eval-wall`'s two),
in `ownSuites` in `flake.nix`.
