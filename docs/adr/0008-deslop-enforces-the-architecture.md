# Deslop enforces the architecture, and adapters get their own layer

## Context

Each top folder is a layer: the frontend knows no vendor, adapters only wire
inputs to entry points, and only `flake.nix` imports `lib/`. Held by discipline
alone, such a layering drifts in small ways nobody notices.
[Deslop](https://github.com/Ivy-Apps/deslop) reads every path literal in the
repo as an import edge and checks the resulting graph against rules.

## Decision

- **Deslop checks the import graph.** `just architecture` runs `deslop check
  .` against `deslop/rules/architecture.yaml`, and both `just check` and
  CI's `rest` job run it, so CI fails on a violation.
- **The kernel has its own rule set.** The same recipe runs `deslop check
  kernel` against `kernel/deslop/rules/`: its ranks, layers and test code
  ([ADR 0032](0032-kernel-ranks-and-layers.md)).
  `kernel/deslop/baseline.yaml` lists the known breaks and only shrinks.
  Prelude's IO needs no import, so an hlint rule covers it.
- **Each rule has a planted fault**, in the `faults.yaml` beside its `rules/`.
  The same recipe runs `rules-check faults`, which fails on a rule that has no
  fault or stays green on it. For the root rules, `rules-check alive` also
  fails on a pattern that names no module.
- **Each folder lists all it may import.** An entry point is a part's
  `default.nix`:

  | Folder | May import, beside itself |
  |---|---|
  | `kernel/` | nothing |
  | `frontend/` | the entry points of `kernel/` and `tools/`, `docs/`, `.claude/skills/` |
  | `backends/<vendor>/` | the entry points of `tools/`, the root `CLAUDE.md` |
  | `tools/<name>/` | the entry points of `tools/`, the root lint configs, `.github/` |
  | `apps/<name>/` | the entry points of `tools/` |
  | `modules/<name>/` | the entry points of `tools/` and `apps/` (ADR 0030) |
  | `adapters/` | every entry point, flake inputs |
  | `shells/` | the entry points of `tools/` and `frontend/`, flake inputs |
  | `lib/` | flake inputs |
  | `flake.nix` | `lib/`, `shells/`, `adapters/`, the entry points of `tools/` and `apps/` |

  A part that needs more takes it as an argument from its adapter. So a
  backend is handed the frontend, and never imports it.
- **`adapters/` is its own layer.** An adapter takes `inputs`, picks what a
  part needs (packages, `flake = false` sources) and calls its
  `default.nix`. It assembles nothing, so it does not belong in `lib/`.
- **The other root rules.** Nothing imports `flake.nix`, and only it imports
  `lib/` (`the-flake-and-lib-are-private`). Every file is in a folder the
  rules cover (`known-place`). A role never reads another role
  (`roles-climb-the-ladder`), nor a profile another profile
  (`profiles-are-isolated`).
- **`deslop/rules/tests.yaml` makes every script keep its test.** Deslop lists
  every file as a module, so `exists` rules can ask for a companion. It has no
  baseline entries: a gap is an exclude with a reason.
- **Packaged by Deslop's own flake.** `github:Ivy-Apps/deslop` is a flake
  input following our `nixpkgs`, built from its prebuilt release binaries, and
  the default dev shell takes the package from it. Bumping it is `nix flake
  update deslop`.

## Consequences

- **A kernel baseline row names a rule and a module, not the import.** A
  second break of that rule in a listed module passes.
- **Dynamic paths cannot be judged.** `builtins.readDir dir` or `readFile
  file` with a computed path names no file Deslop can resolve. They are
  accepted in `deslop/baseline.yaml`, which `deslop baseline .` regenerates
  and nobody edits by hand. `just architecture` fails on any other row there. A new dynamic path fails the check until it is
  baselined, so someone looks at it.
- **`deslop/rules/` holds only rule files.** Anything else there, a README
  included, breaks rule loading.
- **Deslop cannot express "must be imported by"**, so an orphan part goes
  unnoticed.
- **The graph is browsable.** `deslop explore .` writes
  `deslop/diagram/index.html` (gitignored). `explore.yml` publishes it to
  GitHub Pages: `main` at the site root, each same-repository pull request
  under `pr/<n>/`.

## Considered options

- **Keep adapters in `lib/` and narrow the lib rule to `lib/default.nix`.**
  Rejected: it keeps a `lib -> ... -> lib` loop at directory level and gives
  the glue no rule of its own.
