# Scripts get checks per technology

## Context

Agents here maintain Haskell, Python, shell and TypeScript as well as Nix.
`just check` sees them all but takes minutes, so an agent editing one script
needs a faster answer. A pull request waits for CI, so a check that runs in
two jobs or on two systems makes every pull request slower. The factory runs
x86_64-linux, and aarch64-linux is supported too.

## Decision

- **Groups are a name prefix.** Each check is `<tech>-<kind>`, such as
  `shell-actionlint`, in `programs/tech-checks/`. `checks.<system>.<name>`
  must be a derivation, so a nested group is not possible: the prefix is the
  group.
- **`just tech <tech>`** builds every `<tech>-*` check for this system. It
  prints `All good (N)`, or every failure verbatim and exits nonzero. A group
  with no checks fails, so a typo in a matrix value cannot pass with nothing
  built.
- **Fast by construction.** A tech check takes its source through
  `lib.fileset`, evaluates no host and uses no import from derivation. A
  commit that touches none of its files reuses the store path.
- **CI builds each check once, on x86_64-linux.** The `tech` job in
  `check.yml` runs one `just tech` per matrix row in parallel: `shell`, `ts`,
  `python`, `haskell` and `rest`. `just tech rest` builds every check no other
  row takes, computed from the matrix itself, so a check without a row still
  runs. It also runs what is no flake check: statix, deadnix, Deslop, the
  format check and `nix flake check --no-build --all-systems`.
- **One check is not built by CI:** `eval-wall`, the real wall around an eval
  turn, as GitHub's runner refuses bubblewrap. `not_in_ci` in the Justfile
  names it, and only `just check` builds it.
- **No path filter on `tech`.** It would have to list `flake.lock`,
  `flake.nix` and `programs/tech-checks/` too, and forgetting one hides a
  failure.
- **The `arm` job builds the same checks on aarch64-linux**, on main and on a
  manual run. On a pull request it builds only when `flake.lock` or
  `check.yml` changed, and else ends green and says so. A filter is fine here:
  what it misses is no hidden failure, as main builds everything and shows it.
- **The `guards` job compares with main.** It fails when a frozen event sample
  changed or was deleted, and prints one notice when a rule, a fault or a check
  changed. The files are in the job's summary.
- **`ci-ok`** needs `tech`, `arm` and `guards`, and is the one status check
  branch protection requires. Every job sets `allow-import-from-derivation = false`.
- **One formatter door.** `formatter` is `pkgs.treefmt.withConfig` in
  `programs/tech-checks/formatter.nix`. A language adds an entry, not a flake
  input or a git hook, and `just format --ci` in `just check` enforces all of
  them.

### Shell

`shell-actionlint` (workflows), `shell-lint` (every `.sh`, `.bats` and
`.bash`), `shell-format` (shfmt and `just --fmt`), `shell-just` (recipes, and
no `{{ }}` on a sudo line), `shell-limits`, `shell-script-tests` (every bats
suite but the two that `eval-wall` runs, each running the `.sh` beside it with stubs for what it calls) and
`shell-embedded` (the `writeShellApplication` wrappers no other check builds).
The lint rules live in `programs/shell-check`, shared with
`writeShellApplication`. `shell-script-tests` and `shell-embedded` exist on
Linux only, as `llm-agents` has no x86_64-darwin package.

`shell-limits` keeps logic where the other checks can see it, in a `.sh`:

| Side | Measures | Limit |
|---|---|---|
| Just | Every line of a recipe's body, from `just --dump` | 30 |
| Nix | A `''` string in a shell sink, found by `ast-grep` over `nix-shell-strings.yml` | 5 |

- The Nix sinks are an allowlist: `writeShellScript`, `writeScript`,
  `launcher`, Home Manager's `entry*`, `text` in `writeShellApplication`, and
  bindings such as `script`, `reload`, `shellHook`, `Exec*`, `*Phase`,
  `pre*`, `post*` and `activation.*`. So `writeText` data stays free.
- A Nix count is source lines between the delimiters. Blank lines and
  comments count, and a multi-line `${ }` counts by the lines it spans.
- One fixture per side (`shell-limits.just`, `shell-limits-check.nix`) proves
  the boundary and the negatives on every run.
- No exemption list: what breaks a limit moves out.
- Known gaps: `runCommand` bodies, a let-bound string spliced into a script
  by name (`${snippet}`), and multi-line double-quoted strings.

### Python

`python-lint`, `python-types` and `python-tests` cover every `.py`, against
the root `pyproject.toml`.

- A test sits beside its script and keeps the name literal:
  `test_read-guard.py`. Only `--import-mode=importlib` can import a hyphen.
  `guard_harness.py` and `bash_corpus.py` are helpers with no companion.
- A guard test feeds JSON to the built guard, whose path arrives through the
  check's environment, so packaging stays covered. Importing `main` would
  not.
- `bash_corpus.py` holds what `bash_commands.parse` must read, and `bash -n`
  judges each parse verdict. shfmt's JSON is no stable format and a guard
  fails open on a broken adapter, so this table catches a shfmt change. It
  needs real shfmt: `programs/agents/conftest.py` takes it from `$SHFMT`.
- `analyze.py` reads Bash with regexes, since a single stdlib file cannot
  import the adapter. A differential test in `test_analyze.py` compares it
  with shfmt's reading; a difference is allowlisted with its reason, and an
  entry that stops differing fails.
- Stdlib-only scripts run their tests under the bare python in
  `STDLIB_PYTHON`, so an import of hypothesis cannot pass here and fail when
  deployed.
- pytest and hypothesis live in the check's `python3.withPackages`, never in
  a runtime closure. A deployed skill filters `test_*.py` out.

### TypeScript

`ts-lint`, `ts-types` and `ts-test` cover `programs/playwright`.

- `verbatimModuleSyntax` refuses `import` in a CommonJS file, so the sources
  are ES modules. The compiled packages sit side by side in
  `lib/node_modules`, because an ES module resolves by directory and ignores
  NODE_PATH.
- `tsgo` and Biome come from nixpkgs. From the lock file, `typescript` would
  resolve as viem's optional peer and ship in the runtime closure.
- `biome.json` sits at the repository root: Biome refuses a nested root
  configuration, and treefmt runs from the root.

### Haskell

`haskell-tests`, `haskell-lint`, `haskell-solver` and `haskell-runners` cover
the kernel; `.claude/rules/haskell.md` says how to run them.

## Consequences

- Tech checks are ordinary flake checks, so `just check` builds them too,
  through the same `_build-checks` as `just tech`: a few seconds of duplicate
  lint, and a failure prints its whole `nix log`. A tech check outside
  `checks` would gate nothing, so none lives anywhere else.
- A new `<tech>` joins the `tech` matrix in `check.yml`; until then `rest`
  builds its checks. A new job joins `ci-ok`'s `needs`.
- Nothing stops someone from deleting `rest` from the matrix but a comment.
  `arm` on main would still build its checks.
- A break on aarch64-linux alone can reach main when neither `flake.lock` nor
  `check.yml` changed. Main then shows red.
- `just check` evaluates all systems, which takes more time and memory than
  this system alone.
- `.claude/rules/tech-checks.md` holds the working rules: naming, the `just
  tech` contract, the limits and test companions.

## Considered options

- **ARM in its own workflow with a `paths` filter.** Rejected: a required check
  of a workflow its path filter skips
  [stays Pending and blocks the merge](https://docs.github.com/en/pull-requests/how-tos/merge-and-close-pull-requests/troubleshooting-required-status-checks),
  and `ci-ok` cannot need a job of another workflow.
- **Both systems on every pull request.** Rejected: it builds every check
  twice, and main shows an ARM break anyway.
- **treefmt-nix.** Rejected: a new input for presets worth three lines each.
- **Git hooks for formatting.** Rejected: hooks can be skipped, so CI must run
  the check anyway.
