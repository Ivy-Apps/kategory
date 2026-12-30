---
paths:
  - "backends/claude-code/default.nix"
  - "backends/claude-code/check.nix"
  - "backends/claude-code/config-check.nix"
  - "backends/claude-code/codegen/**"
  - "backends/claude-code/budget/**"
  - "backends/claude-code/statusline/**"
  - "backends/claude-code/kategory-relay/**"
---

## Claude Code backend: flavors, codegen and budget

**Changing the Claude Code setup means editing `default.nix` and nothing else.**
The backend contract: `.claude/rules/agents-backend.md`. Installing:
`claude-code-install.md`; the hook adapter: `claude-code-hooks.md`.

- `default.nix` - the flavors, each its list of profiles plus Claude settings:
  `claude` and `claude-ts` get `base qa tenx local`, `claude-web-ui`
  `base qa web-ui tenx local`, `claude-all` `base qa web-ui pm tenx local`,
  `claude-factory` `base qa tenx factory`. `local` and `factory` are the
  caller's slots, empty unless given (`agents-profiles.md`). The attr key
  is the binary name, so a flavor's name is written once. `mkRows` lists a
  setup's agent files with what each holds: `flavors` hands them to
  `agents.manifest`, and claude-kategory installs from them.
- `kategory/` - `claude-kategory`, the flake package: the factory flavor in
  `~/.claude-kategory` for anyone with Nix. It reuses `mkTarget` and
  `load.sh`, copies the files with every `~/.claude` path rewritten
  (`relocate.sh`, which fails the build on a form it misses), and passes the
  harness settings as `--settings`, so `settings.json` and `.claude.json` stay
  the user's.
- `kategory-relay/` - `claude-kategory-relay`, which opens the next session in a
  HERDR tab after a handover: the kernel's program plus all it needs of Claude
  Code, as a JSON data file. `kategory/relay-host.sh` names it in `AGENT_RELAY`.
- `codegen/` - pure, Claude's format: `settings.nix` (base settings,
  `withSecretFileGuard`), `profile.nix` (a folded profile as a flavor's files),
  `role.nix` (a role as `agents/<name>.md`), `mcp.nix` (`toWire`, no
  derivations, which is what makes it testable), `hooks.nix` (a profile's
  hooks as one settings entry per event, appended like `withSecretFileGuard`)
  and `tools.nix` (Claude's tools by vendor-free name: the one table a role's
  `tools:`, a hook matcher and the hook adapter read).
- `budget/` - the sizes only Claude's format adds, and `skillOverrides`.
- `statusline/` - the program the settings' status line points at.
- `check.nix` - `checks.claude-code`: the MCP wire shape, `withSecretFileGuard`
  and `applies.nix`. `config-check.nix` - `checks.claude-config`: the real
  configuration against its rules and ceilings, every flavor's hooks the
  adapter alone and its manifest the guards.

### Budget and hidden skills

`budget/budget.json` holds ceilings on what Claude's format adds: each flavor's
model-invocable skill listing and each rendered subagent's frontmatter.
`just skill-budget` prints it with the agnostic table.

The factory's settings, which claude-kategory starts from, turn off the
built-ins the harness never uses. These are measured choices: none was used.

- `disableBundledSkills` and `syncClaudeAiSkills: false` remove the bundled
  and claude.ai-synced skills. `skillOverrides` hides only what they leave,
  by name, `user-invocable-only` so `/name` still works.
- `enableArtifact: false`, and `CLAUDE_CODE_DISABLE_EXPLORE_PLAN_AGENTS` drops
  the built-in Explore and Plan agents.
- `disableClaudeAiConnectors` drops the Claude Docs connector.
- Bare tool names appended to the base deny list remove the tools from
  context: Remote Control's bridge tools and its `claude-code-remote` MCP
  server (`mcp__claude-code-remote__*`), and unused deferred tools.
  `SendUserFile` is denied too: it errors, and the user chose to remove it.
- Auto mode is maximally lenient, as the user chose. `autoMode.soft_deny` is
  Secret Values alone: it replaces every built-in soft deny. `hard_deny` stays
  unset, so the built-in Data Exfiltration hard deny stays. `autoMode.allow`
  keeps `"$defaults"` and adds Researcher Spawns, its tool list taken from the
  role, and Harness Work.

`backends/claude-code/context-cuts.jq` lists each of these values by hand.
`checks.claude-config` runs it on claude-factory's settings and
`checks.kategory` on claude-kategory's. `checks.claude-config` also fails if a
catalog skill lands on the hidden list.

### Subagents

`codegen/role.nix` renders each role as `~/.claude/agents/<name>.md`. A
spawned general-purpose agent starts at about 43k tokens, 18k of that MCP
schemas; a role far lower (reviewer 6.0k, implementer 13.3k, measured before
the last refactor), so flows spawn roles freely.

- Capabilities become a `tools:` allowlist, which also removes MCP and the
  Skill listing, and `omitClaudeMd` is set. Never add `ToolSearch` to a deny
  list: that inlines every deferred tool. Path-scoped `.claude/rules` still load
  on a Read, and on a shell command that views one file with no pipe or
  redirect (`cat`, `head`, `sed -n`, `rg`).
- **No role has the Skill tool**: `roles/golden.nix` shows none with the
  `skill` capability. A role gets `skills:` preloads for what it always needs
  and reads any other skill by path (`agent.md` "Skills and git"). The
  capability stays for `kernel/hooks.nix`'s `state-begin-skill`, which matches
  the leads' Skill tool. A preload
  expands `${CLAUDE_SKILL_DIR}`, but `$ARGUMENTS` becomes empty: a preloaded
  skill must not depend on it.
- **A role has no root `CLAUDE.md`.** The brief names its checks, and
  `building.md` and the house-rules brief read the repo's file on demand.
- `checks.claude-config` holds the renders to known fields only, a `tools` list
  with no MCP, every preload in `base`, the factory section in the factory's
  render alone, and each role under its ceiling. A new documented field goes in
  its list and in `frontend/lib/role.nix`.
- The session analyzer `backends/claude-code/analyze/analyze.py` names a role's
  loop step from its agent type, so a spawn site that names a role needs no
  matching brief.

### MCP wire format

`codegen/mcp.nix`'s `toWire` dispatches on the catalog's `type` through an
attrset (`mkLocal` is Claude's `stdio`, `mkRemote` its `http`), so a transport
with no entry aborts evaluation. A local server's `env` becomes `${VAR}`
references that Claude Code expands from the wrapper's environment.

### Secret file guard

The wrapper exports a secret file's **path**. Where one is exported,
`withSecretFileGuard` adds `Read` deny rules over `/run/secrets` and
`/run/secrets.d`. The shell is the frontend's `secret-guard`, a hook every
flavor gets through the adapter (`claude-code-hooks.md`). **This is
protection against accidental reads, not a security boundary**: every
`qa-node` script must read the variable, so no filter over command text can
close it.
