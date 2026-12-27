---
paths:
  - "flake.nix"
  - "flake.lock"
  - "lib/caches.nix"
  - ".github/dependabot.yml"
  - ".github/workflows/**"
---

## Dependency Updates

**`nixpkgs` tracks `nixpkgs-26.05-darwin`, not `nixos-26.05`. That is deliberate - do not "fix" it.**

Both branches fast-forward along `release-26.05`, but different Hydra jobsets advance them, so they land on different revisions. A rev from `nixos-26.05` is guaranteed to have *Linux* binaries in `cache.nixos.org`; darwin coverage is incidental, and a darwin cache miss costs hours of local compilation.

CI jobs that only query substituters, such as `pr-review.yml`'s `review` job, must list the public caches of `lib/caches.nix`, or they miss what the caches hold. The flake check `cache-guard-substituters` enforces it.

Dependabot splits nix inputs into `nixpkgs-core`, `ai` (agent tooling and skill sources) and `ungrouped` (a catch-all matching everything else), so a nixpkgs rev that fails does not also hold back llm-agents and the skills, and an input nobody classified still gets updates instead of silently freezing. `ungrouped` restates the other two memberships in `exclude-patterns` because dependabot has no group-reference syntax; keep them in step.

After a Claude Code bump (`llm-agents`, in the `ai` group) or any other agent update, run both hook probes. `just probe-agents-hooks` drives the pinned `claude` against a scripted local model and diffs the hook contract our hooks rely on against `programs/claude-code/hooks/contract/snapshot.json`. `just probe-agents-hooks --live` runs it on haiku with your login, in auto mode, and checks the subagent, skill and deny surface the `state` hooks rely on (`live.py`); it costs a few haiku turns. Paste each summary line (`probe-agents-hooks: claude-code <version> PASS|FAIL`, `probe-agents-hooks --live: ...`) into the bump PR body, with the live table, and on a FAIL the snapshot diff too. A diff the hooks do not care about is accepted with `just probe-agents-hooks --update`; one they do is fixed in the hooks first. On a machine whose managed settings allow only Anthropic's API the offline probe says REFUSED: run `--live` there, and both on a machine without that policy. It probes Claude Code only for now.

Dependabot's `npm` ecosystem updates `programs/playwright/pnpm-lock.yaml`, except `playwright`, which stays at nixpkgs' version. It cannot update `pnpmDeps.hash`, so `.github/workflows/pnpm-hash.yml` computes it with the base commit's flake, commits it to the Dependabot branch and dispatches `check.yml` there, because a push with `GITHUB_TOKEN` starts no CI.
