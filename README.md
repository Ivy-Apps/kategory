# kategory

Reliable coding agents through state machines.

`claude-kategory` is Claude Code with this repo's agent harness. Give
`/engineer` a task and it plans, asks you the decisions, builds and opens a
pull request. `kategory-factory` serves your repositories to your phone.

One command installs both. Nothing to clone:

```sh
nix profile add "github:Ivy-Apps/kategory" \
  --extra-experimental-features "nix-command flakes"
```

Then: [log in and start](docs/KATEGORY.md#install).

> [!WARNING]
> Experimental and use at your own risk. Agents read files, run commands and
> can send what they read to the services they use. Read the
> [Disclaimer](docs/KATEGORY.md#disclaimer) first.

## Docs

| Doc | Purpose |
|-----|---------|
| [docs/KATEGORY.md](docs/KATEGORY.md) | Install, update, the factory, OpenCode and the disclaimer |
| [docs/harness/README.md](docs/harness/README.md) | How the harness works and why |
| [docs/adr/](docs/adr/) | Architecture decisions |
| [docs/ologs/](docs/ologs/) | Ologs: one picture per question about how something works |

## Directory Structure

```
flake.nix       - outputs: packages, apps, devShells, checks
lib/            - flake helpers (systems, binary caches)
adapters/       - bind flake inputs to the parts below
kernel/         - the `state` kernel, in Haskell
frontend/       - vendor-free agent config: instructions, skills, roles
backends/
  claude-code/  - the Claude Code build (claude-kategory, kategory-factory)
  opencode/     - the OpenCode build (opencode-kategory)
apps/           - products beside the harness, such as `olog` and `qa`
tools/          - checks and build helpers for any project
modules/        - Home Manager modules a host imports
shells/         - dev shells
deslop/         - architecture rules
docs/           - harness docs, ADRs and ologs
```

## Common Commands

Run each inside the dev shell: `nix develop -c just <recipe>`.

```shell
# Lint, architecture, format, spelling, size budget and `nix flake check`
just check

# Lint, architecture, format and every check for this system
just quick-check

# Mutants no test kills on the lines changed since origin/main (advisory)
just mutation-diff
```

## License

MIT: see [LICENSE](LICENSE).
