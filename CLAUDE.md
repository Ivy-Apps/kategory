# kategory

The agent harness: the vendor-free agent config, its Claude Code and OpenCode
builds, and the `state` kernel that drives each task as a state machine.
Entry point: `flake.nix`.

## Directory Structure

```
flake.nix       - outputs: packages, apps, devShells, checks, homeModules
lib/            - flake helpers (systems, binary caches)
adapters/       - bind flake inputs to host-agnostic programs and modules (agents.nix, claude-code.nix)
kernel/         - the Haskell `state` kernel, its own Cabal package
modules/        - Home Manager modules a host imports (state-listener)
programs/       - reusable, host-agnostic program configs
programs/agents/- agent-agnostic config shared by every coding agent (instructions, skills, subagent roles)
programs/olog/  - `olog`, its own Haskell package: checks and draws ologs
programs/tech-checks/ - `<tech>-<kind>` checks, treefmt
programs/shell-check/ - `writeShellApplication` and its rules
shells/         - dev shells (default for repo recipes)
deslop/         - the architecture rules `deslop check .` enforces, and their baseline; the kernel's: `kernel/deslop/`
docs/           - harness docs (docs/harness/) and ADRs (docs/adr/)
.claude/rules/  - path-scoped detail for agents: each file's `paths:` says when it loads
```
A rule loads only on a Read of a matching path: read code with Read, or Read its rule yourself.
It does not load for a file in another worktree: Read that worktree's rule.

## Reproducibility

**Config plus any prior state gives the same result on what Nix owns.
Everything else is untouched. Applying twice equals applying once.**

- Owned: Nix replaces it fully.
- Keyed: Nix sets only its keys in a file the tool also writes.
- Untouched: never written.

Effect scripts never branch on prior state or on run order. Details:
`.claude/rules/reproducibility.md`, loaded under `programs/`,
`kernel/` and `modules/`.

## Architecture

Imports flow one way: `flake.nix` -> `lib/`, `shells/` and `adapters/` ->
`modules/` and `programs/`, with `modules/` -> `programs/` and
`programs/agents/` -> `kernel/`. `just check` enforces it with
[Deslop](https://github.com/Ivy-Apps/deslop) against `deslop/rules/architecture.yaml`,
and the kernel's own layers against `kernel/deslop/rules/`;
see `docs/adr/0008-deslop-enforces-the-architecture.md`.

- `programs/`: plain Nix functions returning an attrset of derivations. They
  know nothing of hosts, users or activation, so any flake can reuse them.
- `kernel/`: imports nothing outside itself. Nix code enters it by its `default.nix` only.
- `adapters/`: a program never sees `inputs`. An adapter takes `inputs`,
  picks the packages and `flake = false` sources a program or module needs,
  and calls its `default.nix`. No logic, no other imports.
- `modules/`: Home Manager modules, exported as `homeModules.<name>`. They
  take part in a host's activation, so `programs/` need not; each imports
  only `programs/` (`docs/adr/0030-modules-layer.md`).
- `shells/`: dev shells, composed from `programs/`.
- `lib/`: only `flake.nix` imports it; everything else is handed what it needs.

## Checks

**Run the narrowest rung that covers the edit; `just check` runs once, at the end.**

1. A skill, subagent role or instruction `.md` edit: `nix build --no-link .#checks.x86_64-linux.agents`,
   `.#checks.x86_64-linux.claude-config` (size ceilings: `just skill-budget`)
   and `.#checks.x86_64-linux.typos`.
2. A `programs/<x>` or `kernel/` edit: build that program's check - `claude-code`, `claude-config`,
   `python-tests` and `shell-embedded` for `programs/claude-code`,
   `shell-script-tests` for a `.bats` suite, `playwright`, `qa` (Linux only)
   and `just tech ts` for `programs/playwright`,
   `.claude/rules/haskell.md` for Haskell, `typos` - as `nix build --no-link .#checks.x86_64-linux.<name>`.
   A `modules/<x>` edit builds its check the same way (`<name>-module`).
   An added, moved or re-pointed import: `nix develop -c just architecture`.
3. A `.github/` edit: `nix build --no-link .#checks.x86_64-linux.zizmor` and
   `just tech shell`.
4. A `.md` edit or a moved file: `just links`.
5. A script or recipe: `nix develop -c just tech <name>` (`shell`, `python`).
6. A harness behaviour change: `nix run .#harness-dry-run -- probe <flow> <fuel>`
   compares the branch with main's stored baseline; never rerun main by hand.
7. `nix develop -c just quick-check` before handing back mid-work: lint,
   architecture, format and every `checks` derivation for this system.
8. `nix develop -c just check` once on the final state, run as the Checks
   rules in `programs/agents/instructions/lead.md` say. Never after a
   docs-only edit or behind a chained build, lint or test.

## Dependency Updates

**`nixpkgs` tracks `nixpkgs-26.05-darwin`, not `nixos-26.05`. That is deliberate - do not "fix" it.**

Details: `.claude/rules/dependency-updates.md`, loaded when touching the flake.

## Secrets

**Paths only, never values.** A program takes `name -> decrypted-file path`
and reads the file at runtime. `builtins.readFile` on a decrypted path bakes
plaintext into the world-readable store.

Details: `.claude/rules/secrets.md`.

## Agent Configuration

**`programs/agents/` is the vendor-free frontend; each agent's own program is a
thin backend.**

**The logic ladder: pure Haskell >> impure Haskell >> hooks >> prose**
(`.claude/rules/agents-logic-ladder.md`).

Before any kernel edit read `.claude/rules/kernel-architecture.md`: ranks, layers, how to add a feature.
Before any agent design read `programs/agents/VISION.md`.
Details: `.claude/rules/agents-*.md` and `claude-code-*.md`, each loaded only
under its folder; why: `docs/adr/0011-agent-compiler.md`.

## Host

The user's NixOS host config consumes kategory. It lives in the public repo
https://github.com/ILIYANGERMANOV/nixos. Host-side Nix config goes in a PR
there, never here: systemd units, deployment, `flake.lock` bumps of the
kategory input. kategory ships only reusable, host-agnostic programs and
modules.

## Public repository

This repository is public: no IP addresses, tailnet names or private
repository names, ever. The host repo above is public and may be named.
