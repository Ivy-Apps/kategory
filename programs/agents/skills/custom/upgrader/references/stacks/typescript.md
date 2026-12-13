# TypeScript stack

| tool | purpose | standard item | Justfile recipe | CI step | traps |
|---|---|---|---|---|---|
| Biome 2 `biome check --write .` | format and safe fixes | `formatter` | `fmt` | - | Pin the `$schema` version in `biome.json` to the installed CLI. |
| Biome 2 `biome ci --error-on-warnings .` | lint and format check, read-only | `linter` | `lint` | - | Baseline: `biome lint --suppress --reason="baseline"` writes `biome-ignore` comments. Only `lint` takes `--suppress`. |
| ESLint `--suppress-all`, only where ESLint is already in use | lint baseline | `linter` | `lint` | - | It writes `eslint-suppressions.json`. Unused suppressions fail the run until `eslint --prune-suppressions`. |
| TypeScript 7 `tsc --noEmit -p .` | types | `linter` | `lint` | - | 7.0 has no programmatic API. typescript-eslint typed rules and framework tooling still need TypeScript 6 beside it. |
| Vitest `vitest run` | unit tests | `unit-tests` | `test` | - | Plain `vitest` is watch mode. Always pass `run` in recipes. |
| Playwright `toHaveScreenshot` | web UI snapshots | `snapshot-tests` | `snapshots-accept` runs `playwright test --update-snapshots` | Run in the Playwright image; upload `test-results/` with `if: ${{ !cancelled() }}` | Record on Linux only, in the Playwright image of the exact `@playwright/test` version. A golden recorded on a Mac never matches Linux CI. |
| Vitest 4+ browser mode `toMatchScreenshot`, only where browser mode is in use | web UI snapshots | `snapshot-tests` | `snapshots-accept` runs `vitest --update` | Upload the diffs | Goldens sit in `__screenshots__/`, named per browser and platform. Record them in CI or the same container. |
| fast-check with `@fast-check/vitest` | property tests | `property-tests` | runs inside `test` | - | Fix the seed with `fc.configureGlobal({ seed })`. |
| deslop or dependency-cruiser | architecture | `architecture-checks` | `architecture` | - | - |
| StrykerJS with the Vitest runner | mutation | `mutation-testing` | `mutation-diff` runs `stryker run --incremental --mutate <file:lines>` | Its own workflow, never in `just check` | Keep the incremental file between runs. |
| Node setup | CI setup | `ci-just-check` | - | `actions/setup-node` with `node-version-file`, `npm ci`, then `npx playwright install --with-deps` when Playwright is in use | Take the latest action tags, pinned by SHA. |
