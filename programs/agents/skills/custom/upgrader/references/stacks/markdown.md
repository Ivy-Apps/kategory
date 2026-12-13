# Markdown stack

| tool | purpose | standard item | Justfile recipe | CI step | traps |
|---|---|---|---|---|---|
| markdownlint-cli2 `--fix` | format | `formatter` | `fmt` | - | It fixes only the rules that have a safe fix. The rest stay lint errors. |
| markdownlint-cli2 `"**/*.md" "#node_modules"` | lint, the MD0xx rules | `linter` | `lint` | - | Config lives in `.markdownlint-cli2.jsonc` or `.markdownlint.jsonc`. Turn off a rule there, never per file. |
| lychee `--offline --include-fragments .` | links | `linter` | `links` | - | It needs CA certificates even offline. Keep the online check out of `check`: it flakes. |
| typos with `.typos.toml` | spelling | `linter` | `typos` | - | Run it against the committed allowlist only, so no local config hides a typo. |
