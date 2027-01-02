---
paths:
  - "backends/**"
  - "adapters/antigravity.nix"
  - "adapters/claude-code.nix"
  - "adapters/opencode.nix"
---

## Agent backends

**A backend only translates the frontend's output into its vendor's format and
installs it. Catalogs, selection, secret gating, validation, ordering, dedup
and the agnostic budget live in `frontend`
(`.claude/rules/agents-frontend.md`).** Why: `docs/adr/0011-agent-compiler.md`.
Three backends today: Claude Code, OpenCode (`backends/opencode`) and
Antigravity (`backends/antigravity`, experimental).
OpenCode reads its config dir from the store, so it has no `link/` or `load/`.
Its hooks: `plugin/kategory.js`, an OpenCode 2 plugin (`Plugin.define`), keeps
only the memory across calls (sessions, shell history) and reads each stop's
assistant messages with `ctx.session.context()`. It runs
`hooks/opencode_adapter.py` on each OpenCode hook and event. The adapter owns
every mapping to the neutral contract, as `claude_adapter.py` does for Claude
Code: tool names, `STATE_SESSION`, and the usage rows from those messages. The
gaps are listed in the plugin's header and docs/KATEGORY.md.

Antigravity's `launch/` is both `link/` and `load/`: `launch.sh` refuses, then
links the build and starts `supervise.py`, which runs `agy` and stops it when our
hooks do not run. `launch.sh`'s header names the class of each file it writes.
Its hooks: `hooks/agy_hook.py` translates each `agy` event to the neutral
contract, and `hook-wrapper.sh` around it makes a failed translator a deny. Its
checks are the `antigravity-*` ones and `probe-antigravity-hooks`. The gaps:
docs/KATEGORY.md.

A backend is `backends/<vendor>/`, imported only by `adapters/<vendor>.nix`:

| Part | Pure | Owns | Must not |
|---|---|---|---|
| `default.nix` | yes | the flavors: each its list of profiles plus vendor settings; `flavors`, their files for `agents.manifest` | hold agent content |
| `codegen/` | yes | the vendor's format, fields it cannot honour | touch `$HOME`, hold catalogs |
| `budget/` | yes | sizes only the vendor's format adds | repeat the agnostic budget |
| `link/` | no | the paths it writes in `$HOME` | branch on prior state or run order |
| `load/` | no | launch, reload, restart; when each file applies | rewrite config |

- A flavor folds its profiles with `agents.fold`, which already ran the dedup
  guard and narrowed MCP servers and secret files to this host's `secrets`.
- The `claude-factory` flavor is `factory` in `backends/claude-code`,
  deliberately outside `packages`: only a caller that picks it by name
  installs it, with its own `factory` profiles.
- **Honest backend.** A field the vendor cannot honour throws, or degrades in a
  documented way; never dropped silently (a dropped tool list widens a role).
- **One owner per target.** Two store paths for one target path must be an eval
  error, never last-writer-wins.
- **Parse before the first effect.** Everything that can fail (a missing MCP
  secret) fails before `link` writes anything.
- `link` and `load` follow `.claude/rules/reproducibility.md`: converge on what
  Nix owns, leave the rest untouched, idempotent.
- `When` is `Live | NextSession | Restart`: when a changed file reaches a
  running session.
- Adding a backend changes nothing in `frontend`: see
  `docs/adr/0011-agent-compiler.md`.

### Delivery

`checks.claude-delivery`, `checks.opencode-delivery` (both Linux only) and
`checks.antigravity-delivery` (also on an Apple silicon Mac) prove that each
client sends exactly the text we built. Each reads one captured
request per name, taken from the real client against a scripted model.

- **Our text.** One lost, doubled, foreign or meant for another role fails, as
  does a missing role or skill description or tool. Fix the cause: no record
  accepts it. Names with no capture (`notCaptured`) and known `deviations` are
  data in the backend, each with its reason. A stale one fails too. OpenCode
  cannot start its manual-only skills. Claude Code's four other flavors could be
  captured, but are left out by choice. Antigravity's leading roles started with
  `--agent` are not captured: they get the text they get when spawned.
- **The client's own text**, tools included, is pinned as fingerprints, one
  file per flavor: `backends/claude-code/hooks/contract/records/<flavor>.lock`,
  `backends/opencode/records/<flavor>.lock` and
  `backends/antigravity/records/<flavor>.lock`. A record moves when the client
  changed, or when your branch changed a role, a skill or a tool grant. On
  Antigravity it also moves when a long skill gains a part. Two texts of ours
  also count as the client's: the denied tools and auto mode rules in Claude
  Code's settings, and the description and schema of OpenCode's `spawn_agents`.
  The report does not say which moved. A branch with no such change should not
  see it: find out why. Else read what the check names, then run
  `just probe-agents-hooks --update`. It writes the records of all three
  clients, and refuses while our text is wrong.
- **A value that varies** by day or machine gets a mask tied to its line, in
  `clientMasks` (`apps/agent-context/src/AgentContext/Client.hs`).
- **Print.** `just agent-context <name>` prints the whole request, each part
  marked with its owner: `role/researcher`, `lead/plain`, `skill/<name>`. It
  works while a check is red. It shows the first flavor that has the name,
  Claude Code first.
