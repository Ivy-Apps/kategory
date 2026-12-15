# Two-layer typos allowlist, one layer deliberately unmanaged

## Context

`typos` needs somewhere to record false positives. This repo is public, so a
word met while working in a private repo (a client name, an internal codename)
cannot be committed here. typos' ancestor walk stops at the first config it
finds, so a file dropped in `$HOME` applies only to projects with no
`.typos.toml` of their own, and silently stops when one grows a config.

## Decision

- Two layers. A committed `.typos.toml` per project is shared, reviewable and
  the only layer CI sees. A mutable, untracked `~/.config/typos/typos.toml`
  holds the words that must not be disclosed.
- The private layer is passed explicitly with `--config`, which loads it into
  typos' override layer, so `extend-words` from both layers merge. The `typos`
  wrapper (`cli` in `programs/typos/default.nix`) passes it when the file
  exists and runs plain typos otherwise, since typos exits 78 on a missing
  `--config` file.
- The private layer is not Nix-managed. A store-built file would have to come
  from something committed to this public repo, and it would be read-only, so
  no editor or hand edit could append to it. `programs/typos` offers a `seed`
  that a host writes once, when the file is absent, and never again. This is
  a deliberate exception to `.claude/rules/reproducibility.md`.
- typos is pinned to the locked nixpkgs in both `checks.typos` and `just
  typos`. Its dictionary grows every release, so a floating version could turn
  CI red with no change to the repo.

## Consequences

- A word allowed only in the private layer can pass a local run and fail CI.
  `just typos` runs unwrapped against the pinned build CI uses, so it catches
  this before a push.
- The seed's global `extend-exclude` can hide a whole file locally that CI
  still scans, so it holds only machine-generated and encoded content
  (`*.lock`, `*.age`, `*.enc.*`, `secrets/**`).
- The private allowlist is untracked and has no backup.
- A `flake.lock` bump can surface new findings. The fix is to allowlist the
  words, never to unpin typos.

## Considered options

- **Encrypt the private layer with SOPS.** Rejected: it returns the file to
  the store, read-only, so nothing can append to it.
