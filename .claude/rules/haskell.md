---
paths:
  - "**/*.hs"
  - "**/*.cabal"
  - "programs/haskell/**"
---

## Haskell (`programs/haskell`, the kernel in `programs/agents/kernel`, `olog` in `programs/olog`)

Check ladder, fastest first. Stop at the rung that covers the edit:

| Rung | What it does |
|---|---|
| `nix run .#kernel-quick-typecheck` | Reloads a warm per-worktree ghcid session: under 2s warm, ~30s cold. Exit 0 green, 1 GHC errors, 2 no verdict |
| `nix run .#kernel-quick-test -- <FooSpec \| -m pattern>...` | Runs the unit-suite examples the filter selects in that session. Fails when none match. `--rerun`: the last run's failures only. No filter: `kernel-test` |
| `nix run .#kernel-test-<feature> [-- <pattern>]` | `cabal test <feature>-test`, one feature's unit specs, fixed seed: a slice runs its own feature's. Builds only that suite and its deps |
| `nix run .#kernel-test [-- <pattern>]` | `cabal test unit-test`, every feature's unit specs, fixed seed. Refused bare for an agent that can edit: the full suite runs in CI or the final `just check` |
| `nix run .#kernel-e2e [-- <pattern>]` | `cabal test state-e2e`, the E2E suite, fixed seed |
| `nix run .#kernel-lint [-- --full]` | hlint, `fourmolu --mode check`, `cabal-fmt --check` on the files changed since origin/main; `--full` all, as after a lint config change (`kernel-format` fixes the last two) |
| `nix run .#kernel-accept` | Not a check: after a test run, moves each `.actual` newer than its golden over it and deletes the rest |
| `nix run .#kernel-coverage [-- <pattern>]` | Not a check, and in no CI job: `hpc report --per-module` after the unit suite, or the examples the pattern selects |
| `nix develop -c just tech haskell` | One Nix build of every suite and its two checks (`haskell-tests`, and `haskell-e2e` as a part per spec file, side by side), the lint check, cabal's offline build plan and the runners' shellcheck |
| `nix develop -c just check` | Once, at the end |

`kernel-build` is `cabal build all`. `just kernel <runner> <args>` is the same
as `nix run .#kernel-<runner> -- <args>`.

`kernel-build` and the test runners write their full output to a
temp file and print `log: <path>` first. On failure they print the log without
GHC's `[ 1 of 9] Compiling` lines, capped at 200; on success its last 10
lines. Read the log instead of rerunning the check.

In a worktree with no `dist-newstyle`, `kernel-build`, the test runners and the
quick runners first copy the newest one a sibling git worktree has built, and
say so on stderr. GHC rebuilds only what changed. `rm -rf dist-newstyle`
rebuilds cold.

`nix run .#hoogle -- "<type or name>"` searches the libraries by a type, such
as `"(a -> f b) -> [a] -> f ()"`, or a name, offline. It covers the packages
GHC ships and every direct dependency of the kernel and olog, not our own
modules. A dependency you add joins by itself.

`kernel-coverage` lists the code no example ran, by module, function and line,
in the kernel's gitignored `dist-coverage/unrun.txt`. It builds there without
optimization, about 5 minutes cold, and leaves `dist-newstyle` alone. A module
no spec links is in neither the report nor the list. A red suite is reported
too, then fails the run: `Upgrader.Scrub` has a time limit the slow build
misses.

hlint's rules for every package are the root `.hlint.yaml`. The lint runners
and checks add the language and extensions of the package's `.cabal` file, so
an extension is listed there only, and a bare `hlint` lacks them.

Caveats:

- The test runners take the pattern bare, with no `--match` in
  front: `nix run .#kernel-test -- State.Run.Event`. All words join into one
  hspec pattern, a substring of the spec path. They read `--match X` as the
  text "--match X". A pattern must match in that runner's own suite.
- `kernel-quick-test` takes several filters, ORed. `FooSpec` or a path
  `test/run/State/FooSpec.hs` runs exactly that module (`/State.Foo/`); a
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
- `quick-test` and `kernel-test` run `unit-test`, every feature's unit
  specs and no E2E one. `quick-test` says
  how many E2E spec modules it skipped. An E2E spec runs with `kernel-e2e`,
  which builds every component first: the executables. The unit runners
  build only their own suite.
- An idle ghcid session dies after 2h; the next quick call respawns it
  (a cold start is a full load).
- The quick runners take `nix`, `git` and `pgrep` from PATH.

The kernel is one cabal package, `kategory`, with one internal library per
feature. Each module is found by hspec-discover but also listed in its
`kategory.cabal` stanza:

- A library module is `<feature>/<Module>.hs`, in `library <feature>`. Its
  feature dir and the DAG it obeys: `agents-frontend.md`, Kernel.
- A unit spec is `test/<feature>/<Module>Spec.hs`, in `<feature>-testlib`,
  the lowest feature whose testlib covers its imports. Its fixtures
  (doubles, generators) live there too. A testlib depends on `testlib`, its
  own feature and the features below it, and their testlibs:
  `ArchitectureSpec` refuses one above. Its `<Feature>Specs` module runs them
  all (hspec-discover `--module-name`).
- `test-suite <feature>-test` runs one feature's specs; `unit-test` runs
  every feature's, and is the quick runners' first unit. Their Mains are
  `test/main/<feature>.hs` and `test/main/unit.hs`.
- An E2E spec, one that runs the built binaries, git or ctx, is
  `e2e/<Module>Spec.hs`, in `state-e2e`.
- `testlib/`, the private `library testlib`, holds only feature-agnostic
  helpers (`TestHook`, `State.Golden`, `Concurrently`, `State.Files`) and
  depends only on `kategory:effects`.

The executables `state` and `state-hook` hold only `Main` and depend on
`kategory:cli`.

A stanza's `build-depends` lists only what its modules import: another
kernel library as `kategory:<feature>`, never bare. `-Wunused-packages`
under `-Werror` fails a stanza that lists a package it does not use. Only
`cabal build` (`kernel-build`, the test runners) and the Nix checks enforce
it: GHCi turns the warning off after `:load` (GHC #21110), so the quick
runners never report it.

Why this layout:

- A library per feature lets cabal refuse an import the feature DAG does
  not allow, at build time, before any test runs. `ArchitectureSpec`'s
  `allowed` bounds each stanza's `kategory:*` deps as a subset, not an
  equality, since a stanza lists only what it uses.
- `cabal-version` stays at least 3.4: below it a private sublibrary
  shadows a Hackage package of the same name. `Paths_kategory`, not
  `PackageInfo_kategory`, which needs 3.12.
- Every feature has its own testlib and suite, even one with no shared
  fixtures: GHC 9.10 needs one unit per feature for one warm quick-test
  session, and `cabal build <feature>-test` skips the specs of features
  its testlib does not import.
- `default.nix` reads the library list from `kategory.cabal`, so a new
  library cannot drop out of the ghcid repl.
- Local builds take `-fomit-interface-pragmas` (`cabal.project`): GHC
  tracks an import from another unit by its whole interface hash, so
  without it a body edit at `-O1` recompiles every importer in other
  libraries. CI and the installed `state` are Nix builds and skip it.

A new dependency goes in `default.nix` and in each `kategory.cabal` stanza
that imports it. A golden file
under `test/golden` is never created by the check: a missing one fails. Each
run writes the output beside its golden as a gitignored `.actual`. To accept
a changed output, run the suite, then `just kernel accept`, then read
`git diff`.

The frozen events are no goldens, and `accept` never touches them:
`test/golden/events/` holds one payload per event type and version, and
`test/golden/event-cases.tsv` one case per line for every shape the kernel
writes. Both are append-only. A red `SnapshotSpec` on an old line means stored
rows no longer read the same: fix the code, or bump the type's version with an
upcaster (ADR 0023). For a new shape it prints the line to append.

A new Haskell package gets the whole toolset from one call in its
`default.nix`, as `programs/agents/kernel/default.nix` does:

```nix
tooling = haskell.mkPackage {
  name = "foo";            # runners are foo-quick-typecheck, foo-test, ...
  package = unwrapped;     # the haskellPackages derivation
  dir = "programs/foo";    # from the repo root
  root = ./.;              # the same dir, as a path
  sourceDirs = [ "app" "src" "test" ]; # lint and ghcid staleness
  components = {
    libraries = [ "foo" ];   # optional
    # key -> cabal suite; each key gets a runner foo-<key> and a check
    # tests.<key>. `test` is the unit suite: the quick runners and the
    # repl's first unit use it. Another key's runner builds every
    # component first, for the executables its specs run, and its check
    # runs a part per `*Spec.hs` in the dir <key>.
    testSuites = { test = "foo-test"; };
    # optional: feature -> a suite of part of the unit specs; each gets
    # only a runner foo-test-<feature>, no check.
    unitSuites = { bar = "bar-test"; };
    executables = [ "foo" ]; # optional
  };
  testEnv = { env = { }; bins = { }; }; # optional
};
```

Then wire it in `flake.nix` like `kernelDev`: `tooling.apps` into `apps`,
`tooling.shell` as `devShells.foo` (the quick runners enter it), and
`tooling.tests.<key>` as one check per suite, `tooling.lint` and
`linkFarmFromDrvs` of `tooling.scripts` into `programs/tech-checks/haskell.nix`.
The kernel's are `haskell-tests` (`tooling.tests.test`, `unit-test`) and
`haskell-e2e` (`tooling.tests.e2e`). Both run from the same build, which
compiles every suite once, the feature suites too. `haskell-tests` runs its
suite whole. `haskell-e2e` runs a part per spec file, `kernel-e2e-<label>` such
as `kernel-e2e-State.E2E.Chief`, and `kernel-e2e-leftover`, every example no
part took. A part that matches no example fails; the leftover one may be empty.
Install
the package with `dontCheck` and `setBuildTargets` on its executables, so a
profile never waits on a suite or a testlib. A sub-library's dependencies go
in `libraryHaskellDepends`: cabal configures every component even then. Never name the passthru attribute `dev`: stdenv reads a
dependency's `dev` as its dev output.

`olog` is the second package. Its runners are `olog-<call>`, the kernel's
ladder above with `kernel` swapped for `olog` (no feature suites): `olog-test`,
`olog-e2e`, `olog-lint`, `olog-format`, `olog-accept`. Its checks are
`haskell-olog-tests`, `-e2e`, `-lint`, `-solver` and `-runners`. A tool its
specs run goes in `testToolDepends`, since the checks run the unwrapped
binary. Name a multi-output tool's binary output, `lib.getBin pkgs.librsvg`:
stdenv swaps a bare one for its `dev`, which the runners' PATH then lacks.
