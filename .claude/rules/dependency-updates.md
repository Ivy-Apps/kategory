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

Dependabot splits nix inputs into `nixpkgs-core`, `ai` (Claude Code, agent tooling and skill sources), `opencode`, `antigravity` and `ungrouped` (a catch-all matching everything else), so a nixpkgs rev that fails does not also hold back llm-agents and the skills, and an input nobody classified still gets updates instead of silently freezing. `opencode` holds `llm-agents-opencode` alone: an OpenCode bump can break its plugin and pr-review, so a Claude Code bump, or a full bump, never carries it: it bumps in its own PR. `antigravity` holds `llm-agents-antigravity` (Google's Antigravity CLI) alone, for the same reason: a bump can break its backend. The three inputs are the same flake at their own revs. `ungrouped` restates the other four memberships in `exclude-patterns` because dependabot has no group-reference syntax; keep them in step.

After a Claude Code bump (`llm-agents`, in the `ai` group) or any other agent update, run both hook probes and the delivery checks. The offline probe is the flake check `probe-agents-hooks`, which `just probe-agents-hooks` builds and CI runs. It exists only on Linux, so run it on Linux: it drives the pinned `claude` in the Nix sandbox against a scripted local model and diffs the hook contract our hooks rely on against `backends/claude-code/hooks/contract/snapshot.json`. `just probe-agents-hooks --live` runs it on haiku with your login, in auto mode, and checks the subagent, skill and deny surface the `state` hooks rely on (`live.py`); it costs a few haiku turns. Paste both summary lines (`probe-agents-hooks: claude-code <version> PASS|FAIL`, `probe-agents-hooks --live: ...`) into each bump PR body, with the live table, and on a FAIL the snapshot diff too. A diff the hooks do not care about is accepted with `just probe-agents-hooks --update`; one they do is fixed in the hooks first. Where the real login may not be used, such as on the factory, paste the offline line and, in place of the live line and table, a note that `--live` is left to the owner. OpenCode has its own offline probe, the Linux flake check `probe-opencode-hooks`, which `just probe-agents-hooks` also builds: it drives the pinned `opencode` against the scripted model and checks that every event in `vocabulary.json` reaches the kernel or sits on its explicit unsupported list, and that each assistant message lands one `plugin` usage row. Its summary line is `probe-agents-hooks: opencode <version> PASS|FAIL`. An OpenCode bump (`llm-agents-opencode`, in the `opencode` group) is proven by that probe and the `opencode`, `opencode-headless`, `opencode-review-closure` and `opencode-delivery` flake checks. Its PR carries three lines: the Claude Code offline line, the `--live` line or the owner note in its place, and the OpenCode line. An Antigravity bump (`llm-agents-antigravity`, in the `antigravity` group) is proven by the flake checks `antigravity-config` and `antigravity-validate`; the second, Linux only, runs the pinned `agy` on each config folder.

The delivery checks `claude-delivery` and `opencode-delivery` (Linux only), which `just probe-agents-hooks` also builds, fail when the client's own text or tools changed. Read what changed and put the report in the bump PR body. `just probe-agents-hooks --update` accepts it: it writes both clients' records along with `snapshot.json`. It cannot accept a lost, doubled or foreign text of ours: fix that first (`.claude/rules/agents-backend.md`, Delivery).

Dependabot's `npm` ecosystem updates `apps/playwright/pnpm-lock.yaml`, except `playwright`, which stays at nixpkgs' version. It cannot update `pnpmDeps.hash`, so `.github/workflows/pnpm-hash.yml` computes it with the base commit's flake, commits it to the Dependabot branch and dispatches `check.yml` there, because a push with `GITHUB_TOKEN` starts no CI.
