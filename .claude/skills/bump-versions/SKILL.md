---
name: bump-versions
description: Bumps every dependency of this repository in one PR, with no regressions - every flake input but OpenCode's and Antigravity's, the open dependabot PRs, the dependabot npm files and the GitHub Action pins, each at its latest stable. OpenCode and Antigravity each bump in their own PR. Reads the whole upstream changelog range and the current docs of each agent harness whose input moves, maps every change to our files, then proves the bump with the cache guard, the hook probes and old-vs-new binary probes of every mapped change. On a regression it fixes our backend, else keeps the old pin or moves to a newer npm stable version. Writes the PR body with the probe lines and a change table, and closes the superseded dependabot PRs after the merge. Use when the user asks to update or bump the versions in this repository.
disable-model-invocation: true
argument-hint: "[inputs or PRs to focus on] [tips]"
---

# Bump versions

Bump everything to its latest stable in one PR, and prove nothing regressed.
`$ARGUMENTS` (may be empty): inputs or PRs to focus on, or tips.

OpenCode (`llm-agents-opencode`) never rides along: an OpenCode bump can
break its plugin and pr-review, so a full bump leaves it out. Bump it in its
own PR, as a partial bump focused on `llm-agents-opencode`.
The same holds for Antigravity (`llm-agents-antigravity`), whose bump can
break its backend.

A focus makes it a partial bump:

- Run `nix flake update <input>` for each named input, never a bare
  `nix flake update`.
- Touch only those inputs' dependabot groups (`.github/dependabot.yml`):
  `llm-agents` (Claude Code) is in `ai`, `llm-agents-opencode` (OpenCode)
  in `opencode`, `llm-agents-antigravity` (Antigravity) in `antigravity`.
  Skip the npm files and the action pins unless named.
- The PR supersedes only the dependabot PRs of those groups. Name each one,
  and say the others stay open.

Read `.claude/rules/dependency-updates.md` first. It holds the facts this
skill relies on and does not repeat:

- why `nixpkgs` tracks the darwin channel,
- the cache guard,
- the dependabot groups,
- the hook probes and the PR-body lines they print.

Keep evidence in one notes directory under `/tmp`. Write each finding with its
source, so the PR body can cite it.

## 1. Take stock

- List the open dependabot PRs: `gh pr list --author app/dependabot`. Note
  what each one bumps and whether its CI is red.
- List every flake input and its locked rev (`flake.lock`). Note pins that
  stay on purpose, such as an input held to a tag.
- For each agent harness whose input this bump moves, find the old and the
  new version. Three inputs of the same flake pin them: `llm-agents` pins
  Claude Code, `llm-agents-opencode` pins OpenCode and
  `llm-agents-antigravity` pins Antigravity, each at its own rev.
  A full bump moves `llm-agents` only. Read the moving input's
  `hashes.json` at its locked rev and at upstream head (`main`):
  ```
  gh api 'repos/numtide/llm-agents.nix/contents/packages/claude-code/hashes.json?ref=<llm-agents rev>' -q .content | base64 -d
  gh api 'repos/numtide/llm-agents.nix/contents/packages/opencode/hashes.json?ref=<llm-agents-opencode rev>' -q .content | base64 -d
  gh api 'repos/numtide/llm-agents.nix/contents/packages/antigravity-cli/hashes.json?ref=<llm-agents-antigravity rev>' -q .content | base64 -d
  ```
- Check the npm dist-tags of Claude Code:
  `curl -s https://registry.npmjs.org/-/package/@anthropic-ai/claude-code/dist-tags`. Note the `stable` version for step 5.

## 2. Read every change, per harness

Read only the harnesses whose inputs move: Claude Code in a full bump,
OpenCode and Antigravity each in its own PR.

- Read the whole changelog range from the old to the new version. Every line,
  not a keyword scan: a renamed key hides in a line about something else.
  Claude Code: `CHANGELOG.md` in `anthropics/claude-code`. OpenCode: the
  releases of `anomalyco/opencode` (`sst/opencode` redirects there; check
  with `gh api repos/sst/opencode -q .full_name`). Antigravity:
  `CHANGELOG.md` in `google-antigravity/antigravity-cli`.
- Read the current docs for the surfaces we use: hooks, settings,
  permissions, skills, managed settings, statusline, Remote Control.
  Claude Code's docs are at `https://code.claude.com/docs`.
- Map each change to our files with `rg`. Keep a table: change, our file,
  effect (none, improves, breaks), how to prove it.
- Search the upstream issues for regressions in the new versions that touch
  a surface we use.

A change with an effect on us gets a probe in step 4.

## 3. Bump

- Update every input but `llm-agents-opencode` and `llm-agents-antigravity`
  (a partial bump: `nix flake update <input>`). Keep the inputs that stay on purpose:
  ```
  nix flake update $(nix flake metadata --json | jq -r '.locks.nodes.root.inputs | keys[] | select(. != "llm-agents-opencode" and . != "llm-agents-antigravity")')
  ```
- Apply the dependabot npm bumps by hand, then recompute the pnpm hash. The
  rule file says how the workflow does it.
- Pin each GitHub Action to its latest stable release: the full SHA plus a
  `# vX.Y.Z` version comment. Read the release notes for breaking changes.
- Fix what the bumps break, such as a new type error. Each fix is its own
  commit.

## 4. Prove it

- Run the cache guard:
  `nix build --no-link .#checks.x86_64-linux.cache-guard-substituters`.
- Evaluate every host. The hosts live in `ILIYANGERMANOV/nixos`, which
  consumes this flake as its `kategory` input. There, lock `kategory` to
  this branch and run the commands in that repo's `CLAUDE.md`, Checks step 3:
  the Macs, the factories and `lenovo-old`. The `macos-work` eval only proves
  it evaluates. The `macos-main` guard covers the closure the two share
  (that repo's `just/cache-check/cache-check.just`).
- Run `just probe-agents-hooks` on Linux, the only system that has its
  checks. It builds the offline hook probe and the delivery check of each
  client. If one fails:
  1. A delivery check says OUR text is at fault: fix that first. `--update`
     refuses it.
  2. The hook contract differs: settle that diff as the rule file says, before
     any `--update`, which accepts it too.
  3. A client's record changed: save the report in the notes directory. It
     names sections, not words. Pick a request it reaches, print it here and in
     a checkout of the base, and diff the two.
     - Claude Code: `just agent-context <name>`.
     - OpenCode: `nix build .#checks.x86_64-linux.opencode-delivery.prints`, then
       read `result/<flavor>/<name>.txt`. The recipe prints Claude Code first.
  4. Our instructions no longer fit the client: go to "On a regression" below.
  5. They fit: run `just probe-agents-hooks --update`. Rerun
     `just probe-agents-hooks` for its summary lines, then commit the records.
- Run `just probe-agents-hooks --live` where the real login may be used. The
  rule file says when to leave it to the owner.
- Probe every change you mapped in step 2 on the old and the new binary, side
  by side. `${CLAUDE_SKILL_DIR}/references/probe-surfaces.md` lists the
  surfaces and how to probe each one.
- While iterating on an OpenCode fix, run only its checks:
  `nix build --no-link .#checks.x86_64-linux.opencode
  .#checks.x86_64-linux.opencode-headless
  .#checks.x86_64-linux.opencode-review-closure
  .#checks.x86_64-linux.probe-opencode-hooks
  .#checks.x86_64-linux.opencode-delivery`.
- An Antigravity bump is proven by its own checks. All but the first two run the
  new `agy`:
  `nix build --no-link .#checks.x86_64-linux.antigravity-config
  .#checks.x86_64-linux.antigravity-launch
  .#checks.x86_64-linux.antigravity-validate
  .#checks.x86_64-linux.antigravity-hooks
  .#checks.x86_64-linux.antigravity-dead-hooks
  .#checks.x86_64-linux.antigravity-e2e
  .#checks.x86_64-linux.antigravity-launcher
  .#checks.x86_64-linux.antigravity-relay
  .#checks.x86_64-linux.probe-antigravity-hooks`.
  `antigravity-relay` fails when `agy agentapi` changed, by which the relay and
  the wake reach a lead. Build it after a tmux bump too.
  CI has no Mac, and a bump can change how `agy` finds its shell there. So also
  run on an Apple silicon Mac:
  `nix build --no-link .#checks.aarch64-darwin.antigravity-launch
  .#checks.aarch64-darwin.antigravity-validate
  .#checks.aarch64-darwin.antigravity-hooks
  .#checks.aarch64-darwin.antigravity-dead-hooks
  .#checks.aarch64-darwin.antigravity-relay`.
  With no Mac at hand, say in the PR body that they did not run.
- Run `nix develop -c just check` once, on the final state. Past about 60k
  tokens of context, hand it to a fresh `checker` agent instead.

## 5. On a regression

1. Fix our backend: read the docs, probe the new behavior, change our code to
   match it. Prove the fix with the same probe that failed.
2. If that fails, pick a newer version that is stable, preferring the
   latest. The candidate, only when it is newer than the locked one:
   - Claude Code: the npm `stable` version from step 1. Else keep the old
     lock: do not bump `llm-agents`.
   - OpenCode: the latest release in the history of its `hashes.json` (step
     3 lists it) that passes the probes. Else keep the old lock: do not bump
     `llm-agents-opencode`.
   - Antigravity: the same, with `llm-agents-antigravity`.
3. To pin the candidate, find the rev that ships it. List the commits that
   touched the pin, then read `hashes.json` at each rev as in step 1:
   ```
   gh api 'repos/numtide/llm-agents.nix/commits?path=packages/claude-code/hashes.json' -q '.[].sha'
   nix flake lock --override-input llm-agents github:numtide/llm-agents.nix/<rev>
   ```
   For OpenCode use `packages/opencode/hashes.json` and
   `llm-agents-opencode`. For Antigravity use
   `packages/antigravity-cli/hashes.json` and `llm-agents-antigravity`.
4. Say in the PR why the version is held back.

Never weaken a probe or a check to pass. Accepting a client change you have
read is not weakening one.

## 6. The PR

- One PR for all bumps but OpenCode and Antigravity, which each get their own.
  It supersedes the dependabot PRs of what it bumps: name each one.
- The body holds:
  - a table of old and new versions,
  - the change table from step 2, with the proof of each row,
  - each probe summary line the rule file asks for, and the live table,
  - the delivery report of each client whose text changed,
  - the old-vs-new probe results,
  - for an Antigravity bump, the result of the four `aarch64-darwin` checks, or
    that they did not run for lack of a Mac.
- After the merge, close each superseded dependabot PR with a comment naming
  the merged PR.
