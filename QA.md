# QA

## Run the app

This repository is Nix configuration. It has no web app, no server to start and
no URL, so there is no browser run. Running it means building what the PR
changes and reading the result. Start from a checkout of the PR on Linux.

| The PR changes | Run | Ready when |
| --- | --- | --- |
| `frontend/`, `backends/`, `apps/` or `tools/` | `nix build --no-link .#checks.x86_64-linux.<name>`, names in the `CLAUDE.md` Checks ladder | the build exits 0 |
| `.github/` | `nix build --no-link .#checks.x86_64-linux.zizmor` | the build exits 0 |
| `modules/<x>` | `nix build --no-link .#checks.x86_64-linux.<x>-module` | the build exits 0 |

## Key flows

- `nix develop -c just quick-check` runs lint, architecture, format and every
  `checks` derivation for this system.

## Quirks

- Flakes see only files git tracks. Run `git add -N <new files>` before a build.
- Proof is command output, not video.

## Out of scope

- A host switch or activation: the hosts live in another repository. Never run
  `darwin-rebuild`, `nixos-rebuild`, `factory-deploy` or `factory-ctl deploy`.
- Anything needing a real secret, the macOS Keychain or a darwin host.
- An MCP OAuth login, or a language server serving a real project.
