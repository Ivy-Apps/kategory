# Python stack

| tool | purpose | standard item | Justfile recipe | CI step | traps |
|---|---|---|---|---|---|
| ruff format | format | `formatter` | `fmt` runs `ruff format .`; `check` runs `ruff format --check .` | - | Ignore E501 and ISC001 in the linter: the formatter owns them. |
| ruff check | lint | `linter` | `lint` | - | No baseline file (ruff#1149 is open). `ruff check --add-noqa="# Baseline"` marks old hits inline. |
| basedpyright | types | `linter` | `lint` | - | Baseline: `basedpyright --writebaseline` writes `.basedpyright/baseline.json`. Commit it. It shrinks as errors are fixed. |
| pytest | unit tests | `unit-tests` | `test` | - | `--import-mode=importlib -p no:cacheprovider` in `addopts` keeps runs hermetic. |
| hypothesis | property tests | `property-tests` | runs inside `test` | - | Add `--hypothesis-seed=0` to `addopts` so runs repeat. |
| import-linter `lint-imports` | architecture | `architecture-checks` | `architecture` | - | Contracts live in `.importlinter` or `[tool.importlinter]`. `ignore_imports` holds the baseline. |
| mutmut 3 | mutation | `mutation-testing` | `mutation-diff` | Its own workflow, never in `just check` | Pin one version. Cut its results to the changed lines. |
| uv | CI setup | `ci-just-check` | - | `astral-sh/setup-uv` pinned by SHA, `uv sync --locked`, then `uv run just check` | The cache is on by default on GitHub-hosted runners. |
