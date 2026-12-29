# Haskell stack

| tool | purpose | standard item | Justfile recipe | CI step | traps |
|---|---|---|---|---|---|
| fourmolu and cabal-fmt via treefmt | format | `formatter` | `fmt` runs `treefmt`; `check` runs `treefmt --ci` | - | Keep fixtures out of the formatter, as `git ls-files '*.hs' ':!:fixtures/'` does. |
| hlint `-j4` | lint | `linter` | `lint` | - | Baseline: `hlint --default > .hlint.yaml` writes an ignore for each current hint. |
| GHC `-Wall -Werror` in the cabal file | lint | `linter` | runs inside `test` | - | The module hspec-discover writes trips `-Wall`. Relax `-Werror` for it alone. |
| hspec and hspec-discover | unit tests | `unit-tests` | `test` runs `cabal test all` | - | A global `parallel` breaks tests that change the working directory or the environment. |
| hspec-golden | non-UI goldens | - | `snapshots-accept` records them | - | A missing golden is recorded and the test passes. CI must fail when a golden is missing: check that every golden file is git-tracked. |
| hedgehog and hspec-hedgehog | property tests | `property-tests` | runs inside `test` | - | - |
| deslop rules and `deslop baseline .` | architecture | `architecture-checks` | `architecture` runs `deslop check .` | - | The baseline never fails on an unused entry. Prune it by hand. |
| sydtest-mutation behind a cabal flag | mutation | `mutation-testing` | `mutation-diff base=origin/main` | Its own `mutation.yaml` workflow | Slow. Treat its survivors as advice, not a gate. |

A repo with several formatters gets one `fmt` recipe that runs treefmt.
