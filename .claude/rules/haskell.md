---
paths:
  - "**/*.hs"
  - "**/*.cabal"
  - "programs/haskell/**"
---

## Haskell (`programs/haskell`, the kernel in `programs/agents/kernel`)

Check ladder, fastest first. Stop at the rung that covers the edit:

| Rung | What it does |
|---|---|
| `nix run .#kernel-quick-typecheck` | Reloads a warm per-worktree ghcid session: under 2s warm, ~30s cold. Exit 0 green, 1 GHC errors, 2 no verdict |
| `nix run .#kernel-quick-test -- <FooSpec \| -m pattern>...` | Runs the unit-suite examples the filter selects in that session. Fails when none match. `--rerun`: the last run's failures only. No filter: `kernel-test` |
| `nix run .#kernel-test [-- <pattern>]` | `cabal test state-test`, the unit suite, fixed seed. Refused bare for an agent that can edit: the full suite runs in CI or the final `just check` |
| `nix run .#kernel-e2e [-- <pattern>]` | `cabal test state-e2e`, the E2E suite, fixed seed |
| `nix run .#kernel-lint [-- --full]` | hlint, `fourmolu --mode check`, `cabal-fmt --check` on the files changed since origin/main; `--full` all, as after a lint config change (`kernel-format` fixes the last two) |
| `nix run .#kernel-accept` | Not a check: after a test run, moves each `.actual` newer than its golden over it and deletes the rest |
| `nix develop -c just tech haskell` | One Nix build of both suites and its two checks (`haskell-tests`, `haskell-e2e`), the lint check, cabal's offline build plan and the runners' shellcheck |
| `nix develop -c just check` | Once, at the end |

`kernel-build` is `cabal build all`. `just kernel <runner> <args>` is the same
as `nix run .#kernel-<runner> -- <args>`.

`kernel-build`, `kernel-test` and `kernel-e2e` write their full output to a
temp file and print `log: <path>` first. On failure they print the log without
GHC's `[ 1 of 9] Compiling` lines, capped at 200; on success its last 10
lines. Read the log instead of rerunning the check.

In a worktree with no `dist-newstyle`, `kernel-build`, the test runners and the
quick runners first copy the newest one a sibling git worktree has built, and
say so on stderr. GHC rebuilds only what changed. `rm -rf dist-newstyle`
rebuilds cold.

Caveats:

- `kernel-test` and `kernel-e2e` take the pattern bare, with no `--match` in
  front: `nix run .#kernel-test -- State.Run.Event`. All words join into one
  hspec pattern, a substring of the spec path. They read `--match X` as the
  text "--match X". A pattern must match in that runner's own suite.
- `kernel-quick-test` takes several filters, ORed. `FooSpec` or a path
  `test/State/FooSpec.hs` runs exactly that module (`/State.Foo/`); a
  basename in two dirs runs both and names them; one naming no spec file
  exits 2. Each `-m` starts a pattern, and the words after it join it, as
  `just` drops quoting. Other words join one pattern.
- `kernel-quick-test -- --rerun` reruns the failures of the last filtered
  run, recorded in `dist-newstyle/hspec-failures`. With none recorded it
  says so and runs nothing.
- For a shell with ghc, cabal and ghcid, run `nix develop .#kernel`. The
  default shell has none, and `nix develop` in the kernel dir opens the
  default shell, since the kernel has no flake of its own. The
  `nix run .#kernel-*` runners carry their own toolchain.
- `quick-test` and `kernel-test` run the unit suite only. `quick-test` says
  how many E2E spec modules it skipped. An E2E spec runs with `kernel-e2e`,
  which builds the executables first.
- An idle ghcid session dies after 2h; the next quick call respawns it
  (a cold start is a full load).
- The quick runners take `nix`, `git` and `pgrep` from PATH.

The kernel is one cabal package, `kategory`, with one internal library per
feature. Each module is found by hspec-discover but also listed in its
`kategory.cabal` stanza:

- A library module is `<feature>/<Module>.hs`, in `library <feature>`. Its
  feature dir and the DAG it obeys: `agents-frontend.md`, Kernel.
- A unit spec is `test/<Module>Spec.hs`, in `state-test`.
- An E2E spec, one that runs the built binaries, git or ctx, is
  `e2e/<Module>Spec.hs`, in `state-e2e`.
- A helper both suites share (doubles, generators, fixtures) goes in
  `testlib/`, the private `library testlib`.

The executables `state` and `state-hook` hold only `Main` and depend on
`kategory:cli`.

A stanza's `build-depends` lists only what its modules import: another
kernel library as `kategory:<feature>`, never bare. `-Wunused-packages`
under `-Werror` fails a stanza that lists a package it does not use. Only
`cabal build` (`kernel-build`, the test runners) and the Nix checks enforce
it: GHCi turns the warning off after `:load` (GHC #21110), so the quick
runners never report it.

A new dependency goes in `default.nix` and in each `kategory.cabal` stanza
that imports it. A golden file
under `test/golden` is never created by the check: a missing one fails. Each
run writes the output beside its golden as a gitignored `.actual`. To accept
a changed output, run the suite, then `just kernel accept`, then read
`git diff`.

A new Haskell package gets the whole toolset from one call in its
`default.nix`, as `programs/agents/kernel/default.nix` does:

```nix
tooling = haskell.mkPackage {
  name = "foo";            # runners are foo-quick-typecheck, foo-test, ...
  package = unwrapped;     # the haskellPackages derivation
  dir = "programs/foo";    # from the repo root
  sourceDirs = [ "app" "src" "test" ]; # lint and ghcid staleness
  components = {
    libraries = [ "foo" ];   # optional
    # key -> cabal suite; each key gets a runner foo-<key> and a check
    # tests.<key>. `test` is the unit suite: the quick runners and the
    # repl's first unit use it.
    testSuites = { test = "foo-test"; };
    executables = [ "foo" ]; # optional
  };
  testEnv = { env = { }; bins = { }; }; # optional
};
```

Then wire it in `flake.nix` like `kernelDev`: `tooling.apps` into `apps`,
`tooling.shell` as `devShells.foo` (the quick runners enter it), and
`tooling.tests.<key>` as one check per suite, `tooling.lint` and
`linkFarmFromDrvs` of `tooling.scripts` into `programs/tech-checks/haskell.nix`.
The kernel's are `haskell-tests` (`tooling.tests.test`), `haskell-e2e`
(`tooling.tests.e2e`) and `haskell-upgrader` (`tooling.tests.upgrader`, the
`upgrader-test` suite, run with `nix run .#kernel-upgrader`). Each runs one suite's binary from the same build, so
both suites compile once. Install `dontCheck package`, so a profile never
waits on it. Never name the passthru attribute `dev`: stdenv reads a
dependency's `dev` as its dev output.
