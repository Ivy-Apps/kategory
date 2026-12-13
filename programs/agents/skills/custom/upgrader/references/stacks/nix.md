# Nix stack

| tool | purpose | standard item | Justfile recipe | CI step | traps |
|---|---|---|---|---|---|
| nixfmt via treefmt | format | `formatter` | `fmt` runs `treefmt`; `check` runs `treefmt --ci` | - | - |
| statix and deadnix `--fail` | lint | `linter` | `lint` | - | No native baseline. List disabled statix checks in `statix.toml`. Skip a deadnix hit per line. |
| `nix flake check` | eval and tests | `unit-tests` | `test` | - | In a Nix-only repo the flake `checks` are the tests. |
| `cachix/install-nix-action` | CI setup | `ci-just-check` | - | Install Nix, then run `nix develop -c just check` | Pin the action by SHA. |
| `cachix/cachix-action` | binary cache | - | - | Pushes to the cache on `main` only | Never hand the write token to pull request runs. |
| deslop | architecture | `architecture-checks` | `architecture` runs `deslop check .` | - | - |
| none known | property tests | `property-tests` | - | - | No Nix property tool exists. Leave the item to the owner. |
| none known | mutation | `mutation-testing` | - | - | No Nix mutation tool exists. Leave the item to the owner. |

A repo with several formatters gets one `fmt` recipe that runs treefmt.
