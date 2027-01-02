---
paths:
  - "frontend/profiles/**"
---

## Agents: profiles

`profiles/<name>/profile.nix` - one folder per profile, found by `readDir`. A
profile is the vendor-free part of one setup: `skills`, `instructions`, `mcp`
(server names), `runtime` (packages on PATH), `secretFiles` (variable ->
secret name) and `hooks` (hook module files, `agents-frontend.md`). Profiles are deltas and never import each other; a backend's
flavor lists the ones it gets. `mkProfile` and `append` are in `agents-lib.md`.

- `base` - every flavor: the shared skills, `agent.md`, `roles/shared/common.md`
  in `forRole` for every subagent role, `lead.md` and the `engineer` role's
  topics for the lead (`topics` in `default.nix`), `runtime` (listed in `base/profile.nix`)
  and the state hooks (`kernel/hooks.nix`).
- `qa` - /qa's browser tooling on PATH (`qa-node`, `qa-mp4`, ~2.3 GiB) and
  its wallet key's `secretFiles`: every flavor but the OpenCode and
  Antigravity review ones.
  The `qa` skill stays in `base`, as every flavor's prose names it.
- `web-ui` - figma.
- `pm` - amplitude, linear.
- `tenx` - the `10x-engineer` and `chief` skills: every flavor that folds
  `local` or `factory`. Antigravity's drop `chief`, which needs what `agy` does
  not offer it yet.
- `headless` - its `lead.md` for the lead only: no user is present, so the
  lead answers every question itself and, while no worker or child runs,
  never ends its turn while work remains. A running worker or child wakes
  it with its hand-back. One exception: after a context handover it ends the turn, and
  the workflow's `apps/pr-review/review-loop.sh` starts a fresh session
  with `state init --resume <run>`. A CI flavor adds it on top of `local`; no Claude flavor lists it.
  The OpenCode and Antigravity review flavors are `base headless`, without
  `qa`, `tenx` or `local`.

`local` and `factory` are slots, not folders: kategory ships no personal
profile, so each is empty unless the caller passes it in `profiles = { local,
factory }` (`agents-frontend.md`). `local` goes to every non-factory flavor,
`factory` to `claude-factory` and `claude-kategory`.

Every flavor gets every shared skill. An optional skill (`agents-skills.md`)
stays installed in every profile whose prose names its path; one with no
reader yet, a user command, in every profile its user types it in.
`checks.agents` (`lib/passes/skill-reads.nix`) fails on a
`~/.claude/skills/<name>/` read of a skill not installed where the reader
runs. A read in prose form ("the grilling skill's SKILL.md") it does not
parse: keep its skill installed by hand.

`secretFiles` maps a variable to a secret **name**, for a program that reads
the file itself: the backend exports the decrypted file's **path**, never its
value (`QA_EVM_KEY_FILE` -> `qa-sepolia-key`, on `macos-work` only). A host
without the secret gets no variable.

### Adding things

- **Profile**: add `profiles/<name>/profile.nix`, then list it in a flavor.
- **Tool on PATH**: add the package to a profile's `runtime`.
