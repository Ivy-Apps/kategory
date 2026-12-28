# Shell stack

| tool | purpose | standard item | Justfile recipe | CI step | traps |
|---|---|---|---|---|---|
| shfmt via treefmt | format | `formatter` | `fmt` runs `treefmt`; `check` runs `treefmt --ci` | - | Set the indent and other options once, in the treefmt config. |
| shellcheck | lint | `linter` | `lint` | - | No native baseline. Mark each old hit `# shellcheck disable=SCxxxx # <why>` on its line. |
| bats | unit tests | `unit-tests` | `test` | - | A flaky suite needs a repeat recipe that runs one file n times. |
| none known | property tests | `property-tests` | - | - | No shell property tool is in use. Leave the item to the owner. |
| none known | mutation | `mutation-testing` | - | - | No shell mutation tool is in use. Leave the item to the owner. |
