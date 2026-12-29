# kategory

The agent harness: the vendor-free agent config, its Claude Code and OpenCode
builds, and the `state` kernel that drives each task as a state machine.
Entry point: `flake.nix`.

## Directory Structure

```
flake.nix       - outputs: packages, apps, devShells, checks, homeModules
lib/            - flake helpers (systems, binary caches)
adapters/       - bind flake inputs to the parts below (agents.nix, claude-code.nix)
kernel/         - the Haskell `state` kernel, its own Cabal package
frontend/       - agent-agnostic config shared by every coding agent (instructions, skills, subagent roles)
backends/       - one folder per vendor: its build of that config (claude-code, opencode)
apps/           - products beside the harness (olog, same-kernel, playwright, pr-review, harness-dry-run)
tools/          - checks and build helpers for any project
  tech-checks/  - `<tech>-<kind>` checks, treefmt
  shell-check/  - `writeShellApplication` and its rules
modules/        - Home Manager modules a host imports (state-listener)
shells/         - dev shells (default for repo recipes)
deslop/         - the architecture rules `deslop check .` enforces, and their baseline; the kernel's: `kernel/deslop/`
docs/           - harness docs (docs/harness/), ADRs (docs/adr/) and ologs (docs/ologs/)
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
`.claude/rules/reproducibility.md`, loaded under `frontend/`,
`backends/`, `apps/`, `tools/`, `kernel/` and `modules/`.

## Architecture

Each top folder has one rule that lists all it may import, so a new folder in
it is guarded from its first file. Another part is entered by its `default.nix`
only. `just check` enforces it with
[Deslop](https://github.com/Ivy-Apps/deslop) against `deslop/rules/architecture.yaml`,
and the kernel's own layers against `kernel/deslop/rules/`;
see `docs/adr/0008-deslop-enforces-the-architecture.md`.

A short copy of `deslop/rules/architecture.yaml`, the source:

| Folder | Imports, besides itself |
|---|---|
| `flake.nix` | `lib/`, `shells/`, `adapters/`, tools, apps |
| `adapters/` | flake inputs, `frontend/`, `kernel/`, backends, tools, apps, modules |
| `kernel/` | nothing |
| `frontend/` | `kernel/`, tools, `docs/`, `.claude/skills/` |
| `backends/<vendor>/` | tools, `CLAUDE.md` |
| `apps/<name>/` | tools |
| `tools/<name>/` | other tools, `.github/`, the root config files its rule lists |
| `modules/<name>/` | tools, apps |
| `shells/` | flake inputs, `frontend/`, tools |
| `lib/` | flake inputs |

- `frontend/`, `backends/`, `apps/`, `tools/`: plain Nix functions returning an
  attrset of derivations. They know nothing of hosts, users or activation, so
  any flake can reuse them.
- `backends/`: a backend is handed the frontend as an argument and never sees
  another backend.
- `adapters/`: a part never sees `inputs`. An adapter takes `inputs`, picks the
  packages and `flake = false` sources a part needs, and calls its
  `default.nix`. No logic.
- `modules/`: Home Manager modules, exported as `homeModules.<name>`. They take
  part in a host's activation, so the other parts need not
  (`docs/adr/0030-modules-layer.md`).
- `lib/`: only `flake.nix` imports it; everything else is handed what it needs.
- A file outside the folders and root files the rules list fails: a new top
  folder needs its rule.
- A new Deslop rule needs its planted fault in the `faults.yaml` beside its `rules/`.

## Checks

**Run the narrowest rung that covers the edit; `just check` runs once, at the end.**

1. A skill, subagent role or instruction `.md` edit: `nix build --no-link .#checks.x86_64-linux.agents`,
   `.#checks.x86_64-linux.claude-config` (size ceilings: `just skill-budget`)
   and `.#checks.x86_64-linux.typos`.
2. An edit in `frontend/`, `backends/`, `apps/`, `tools/` or `kernel/`: build that
   part's checks - `claude-code`, `claude-config`,
   `python-tests` and `shell-embedded` for `backends/claude-code`,
   `shell-script-tests` for a `.bats` suite and `eval-suite.sh`, `eval-wall` for `wall.sh`, `eval.sh`
   and their `*wall.bats` (Linux only, not in CI), `playwright`, `qa` (Linux only)
   and `just tech ts` for `apps/playwright`,
   `.claude/rules/haskell.md` for Haskell, `ologs` for `apps/olog` or
   `docs/ologs`, `typos` - as `nix build --no-link .#checks.x86_64-linux.<name>`.
   A `modules/<x>` edit builds its check the same way (`<name>-module`).
   An added, moved or re-pointed import: `nix develop -c just architecture`.
3. A `.github/` edit: `nix build --no-link .#checks.x86_64-linux.zizmor` and
   `just tech shell`.
4. A `.md` edit or a moved file: `just links`. A moved file or a rule's `paths:`:
   `.#checks.x86_64-linux.chief-vision` too, which fails on a glob that matches no file.
5. A script or recipe: `nix develop -c just tech <name>` (`shell`, `python`).
6. A harness behaviour change: `nix run .#harness-dry-run -- probe <flow> <fuel>`
   compares the branch with main's runs, stored on this machine only; never rerun main by hand.
7. A kernel refactoring: `nix develop -c just same-kernel [base]` replays the local run
   store with both builds of `state` and says `same` or which case differs. By hand only.
8. `nix develop -c just quick-check` before handing back mid-work: lint,
   architecture, format and every `checks` derivation for this system but `eval-wall`.
9. `nix develop -c just check` once on the final state, run as the Checks
   rules in `frontend/instructions/lead.md` say. Never after a
   docs-only edit or behind a chained build, lint or test.

### Evals

**Run one when you edited a step's text, the advice, or an instruction or role
text a lead reads, and you are not certain that it helps:**
`nix run .#harness-dry-run -- --detach eval first-call`, on a clean tree.

- It measures a lead's first call only, no reviewer's text (issue 304).
- The last line is the outcome: exit 0 says only that the runs were compared.
- Read the moved cases first. On a significant result also count both sides' `timeout` turns:
  a busy machine can look like a worse harness.
- Report every run, not only the one you like.
- Refresh the baseline (`--save`) only from main, with the first complete run.
- Never write a case or its answer into the prose.
- CI never runs one.

## Dependency Updates

**`nixpkgs` tracks `nixpkgs-26.05-darwin`, not `nixos-26.05`. That is deliberate - do not "fix" it.**

Details: `.claude/rules/dependency-updates.md`, loaded when touching the flake.

## Secrets

**Paths only, never values.** A program takes `name -> decrypted-file path`
and reads the file at runtime. `builtins.readFile` on a decrypted path bakes
plaintext into the world-readable store.

Details: `.claude/rules/secrets.md`.

## Agent Configuration

**`frontend/` is the vendor-free frontend; each `backends/<vendor>/` is a thin
backend.**

**The logic ladder: pure Haskell >> impure Haskell >> hooks >> prose**
(`.claude/rules/agents-logic-ladder.md`).

Before any kernel edit read `.claude/rules/kernel-architecture.md`: ranks, layers, how to add a feature.
Before any agent design read `frontend/VISION.md`.
Details: `.claude/rules/agents-*.md` and `claude-code-*.md`, each loaded only
under its folder; why: `docs/adr/0011-agent-compiler.md`.

## Host

The user's NixOS host config consumes kategory. It lives in the public repo
https://github.com/ILIYANGERMANOV/nixos. Host-side Nix config goes in a PR
there, never here: systemd units, deployment, `flake.lock` bumps of the
kategory input. kategory ships only reusable, host-agnostic parts and
modules.

## Public repository

This repository is public: no IP addresses, tailnet names or private
repository names, ever. The host repo above is public and may be named.
