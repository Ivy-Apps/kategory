# GitHub Actions stack

| tool | purpose | standard item | Justfile recipe | CI step | traps |
|---|---|---|---|---|---|
| actionlint `-shellcheck="shellcheck -e SC2153"` | workflow lint | `linter` | `lint-actions` | - | Without shellcheck on PATH, actionlint skips the `run:` scripts silently. |
| zizmor `--offline --strict-collection` with `.github/zizmor.yml` | workflow security lint | `linter` | `zizmor` | - | `--strict-collection` fails on any workflow file it cannot parse. |
| workflow shape | CI gate | `ci-just-check` | - | Actions pinned by SHA, `persist-credentials: false`, a `concurrency` group | Write to a cache only from `main`. |
| `.github/dependabot.yml` | action and dependency updates | - | - | - | Without it, SHA pins go stale. |
