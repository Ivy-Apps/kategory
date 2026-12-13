# The kernel is one cabal package with one internal library per feature

The kernel was one cabal package, `state`, with one library built from
eight feature dirs. Only `ArchitectureSpec` kept the features apart: a law
read every import and refused one from a feature above. Cabal saw one
library, so any module could import any other until the suite ran. This
ADR makes each feature its own internal library, so cabal itself refuses an
import the feature graph does not allow. The graph is the one the module
moves of #37 settled.

```text
programs/agents/kernel/
  kategory.cabal      package kategory (was state.cabal)
  category/ flows/ review/ run/ protocol/ effects/ log/ cli/
                      one `library <feature>` each
  app/                exe state, exe state-hook: Main only, on kategory:cli
  testlib/ test/ e2e/ library testlib, test-suites state-test, state-e2e
```

## Decisions

- **One package, `kategory`.** `state.cabal` becomes `kategory.cabal`. The
  package has no unnamed library. The executable and suite names stay
  (`state`, `state-hook`, `state-test`, `state-e2e`): Nix and the prose
  use them.
- **One internal library per feature.** `library category`, `flows`,
  `review`, `run`, `protocol`, `effects`, `log` and `cli`. Each builds from
  its own dir (`hs-source-dirs: <feature>`) and exposes all its modules.
  The libraries stay private: no `visibility: public`.
- **Deps are direct imports.** A library's `build-depends` lists only what
  its modules import, another kernel library always as `kategory:<lib>`.
  `-Wunused-packages` joins the common stanza, so under `-Werror` a stanza
  that lists a package it does not use fails to build.
- **Main-only executables.** `state` and `state-hook` hold only `Main` and
  depend on `base` and `kategory:cli`. `Paths_kategory` lives in `cli`.
- **`cabal-version` at least 3.4.** Below 3.4 a private sublibrary shadows
  a Hackage package of the same name.
- **Nix reads the library list from cabal.** `components.libraries` in
  `programs/agents/kernel/default.nix` comes from the `library <name>`
  lines of `kategory.cabal`. A library added there cannot drop out of the
  ghcid repl, which reloads only the libraries it lists.

## Laws

| Law | Rule | Test |
|---|---|---|
| Features | the feature libraries are exactly the `Feature` cases | `test/category/State/ArchitectureSpec.hs` |
| Own dir | each feature library builds from its own dir only | `ArchitectureSpec.hs` |
| Allowed deps | each feature library's `kategory:*` deps are within `allowed` | `ArchitectureSpec.hs` |
| Listed imports | a module imports only from the libraries its stanza lists | cabal, at build time |
| Used deps | a stanza lists no package its modules do not import | `-Wunused-packages`, in `cabal build` and the Nix checks |

Test paths are under `programs/agents/kernel/`.

The old import law and its `crossings` helper are gone: cabal now refuses
an import from an unlisted library, and the Allowed deps law bounds the
list. The layer law over module names stays.

GHCi turns `-Wunused-packages` off after `:load` (GHC #21110). So the
quick runners never report an unused dep: only `cabal build` and the Nix
checks do.

## Considered options

- **One library, renamed only (option C).** Keep one library and let
  `ArchitectureSpec` alone hold the graph. Rejected: the user chose a
  library per feature and ranked clean boundaries over build speed. It
  stays the fallback if the slower builds below cost too much.
- **Hide each library's internal modules.** Rejected: beyond the request;
  all modules stay exposed.
- **An equality law: deps equal `allowed`.** Rejected: it contradicts
  "lists only what it uses". The law is a subset.
- **`PackageInfo_kategory` over `Paths_kategory`.** Rejected: it needs
  `cabal-version` 3.12, for no gain here.
- **`optimization: False` for local builds.** Not taken: a body edit then
  compiles 1 module in both layouts, but the unit suite runs 51 -> 88 s.

## Consequences

- Cabal refuses an import across features the graph does not allow, before
  any test runs.
- **Slower `-O1` `cabal build`.** Measured on a loaded 16-core box, one
  probe per case:

  | Case | One library | Split | Compiles |
  |---|---|---|---|
  | `State.Run.Event` body edit | 67 s | 123 s | 74 -> 103 |
  | `Fuel` body edit | 119 s | 184 s | 156 -> 175 |
  | Cold build | 123 s | 153 s | - |

  Cause: GHC tracks an import from another unit by its whole-module hash,
  not per name (GHC 9.10 `HsToCore/Usage.hs:257-281`,
  `Iface/Recomp.hs:712-722`). At `-O1` a body edit changes the unfolding,
  so the hash changes and every importer in another library recompiles.
  All extra compiles are library modules.
- The ghcid loop is unchanged: in the multi-repl every component is a home
  unit, tracked per name. A body edit reloads in 0.6 s before, 0.9 s after.
- A test-suite per feature would save no compiles: the test compile counts
  are equal in both layouts.
- The rename makes the first build after it cold, once.
- Known gaps:
  - HLS with many components is untested: the flake ships no HLS.
  - PR #16 must re-apply its stanzas to `kategory.cabal` as
    `kategory:upgrader` on rebase.

## History

- #38: the kernel splits into package `kategory` with one internal library
  per feature; `ArchitectureSpec` checks the libraries and their deps.
- #41: a test-suite per feature replaces `state-test`. Each feature's
  specs live in its private `library <feature>-testlib`, run by
  `test-suite <feature>-test`; `unit-test` runs them all, in CI and
  `kernel-test`. Every feature has a testlib, not only one with shared
  fixtures: GHC 9.10 needs one unit per feature for one warm quick-test
  session. `cabal build all` still compiles every spec, as measured above,
  but a targeted `cabal build <feature>-test` skips the specs of every
  feature its testlib does not import. The upgrader (#16) follows the same
  layout: `upgrader-testlib`, run by `upgrader-test` and `unit-test`, and
  its E2E spec in `state-e2e`, so it has no check of its own.
- #43: local builds take `-fomit-interface-pragmas +RTS -A64m -RTS` in
  `cabal.project`. A body edit no longer changes the interface hash, so
  importers in other libraries no longer recompile: the `State.Run.Event`
  body edit builds in 8.5 s with 1 compile, down from 123 s with 103. A
  cold build takes 105 s. CI and the installed `state` are nix builds,
  untouched.
