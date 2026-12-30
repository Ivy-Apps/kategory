# Agent config is a compiler: one vendor-free frontend, thin vendor backends

## Context

Coding agents converge on the same ideas (a user-scope instructions file, a
directory of skills) and diverge on every detail of where those live. No
filename fits every vendor: Claude Code reads only `CLAUDE.md` at user scope,
never `AGENTS.md`. Adding a role, skill, tool or MCP server should touch one
place, and adding a vendor should not copy any of that logic.

## Decision

The agent config is built like a compiler. `frontend/` is the source
language and the frontend; each `backends/<vendor>` is a backend that only
translates and installs.

```
frontend/        source: roles/ profiles/ skills/ instructions/ mcp/
                         flows/ hooks/
                 lib/: parse, check, fold, passes      [pure, no vendor]
        |  agents.fold [ profiles ]  -> one checked, host-narrowed profile
        v
backends/<vendor>  default.nix: flavors (profile list + vendor settings)
                   codegen/  IR -> vendor format       [pure]
                   link/     store paths into $HOME    [effect]
                   load/     start or reload the agent [effect]
```

- **The frontend installs nothing.** `frontend/default.nix` exports
  vendor-free values: profiles, `fold`, `renderLead`, `renderRole`, roles,
  skills, hooks and the packages they use. Each backend owns where its files
  go. `frontend/` is the set of things not specific to a vendor, not a
  namespace for everything agent-related.
- **A backend is handed the frontend.** Its adapter imports both and passes the
  frontend in as `agents`, so no backend imports `frontend/` or another
  backend (Deslop `a-backend-knows-only-itself`).
- **A profile is one setup's vendor-free part**: `skills`, `instructions`,
  `mcp`, `runtime`, `secretFiles`, `hooks`. One folder each,
  `profiles/<name>/profile.nix`, found by `readDir`: `base`, `headless`, `pm`,
  `qa`, `tenx`, `web-ui`. `local` and `factory` are slots the caller fills
  (`profiles = { local, factory }`), empty by default.
- **A flavor lists profiles and folds them with `append`**
  (`claude-all = [ base qa web-ui pm tenx local ]`). Profiles are deltas and
  never import each other, so what a flavor gets is read off one list. There
  is no `ts` profile: `claude-ts` adds a Claude plugin, a vendor setting.
- **Conflicts throw.** One key with two different values is an eval error,
  never last-writer-wins; the same value twice is fine.
- **Layer order.** Instructions are fragments at a layer, rendered stably
  sorted `agent < context < role < topic`. Profile prose is `context`;
  `lead.md` is the lead's role; topics are last. `mkInstructions { forAll;
  forLead; forRole; }`: the lead gets `forAll` and `forLead`, a subagent role
  `forAll`, `forRole` and its own fragments.
- **Dedup is a guard, not a transformer.** The monoids keep the first
  occurrence; `passes/dedup.nix` throws if a folded profile still holds a
  skill twice or one file at two layers.
- **The vendor rule is transitive.** Nothing under `frontend/` may
  reach `backends/`, even through another folder
  (Deslop `the-frontend-knows-no-backend`). A role reads its own folder and
  `shared/` above it, never another role (`roles-climb-the-ladder`).
- **Parse before the first effect.** A missing MCP secret aborts the launch
  before anything in `$HOME` is written, so no flavor is left half-switched.
- **User memory is Nix-owned.** The Claude backend rewrites
  `~/.claude/CLAUDE.md` and `settings.json` from the store on every launch
  with `install -m 600` (store paths are mode 444, so `cp` over an earlier
  copy fails). What the flake says is what is on disk.
- **A conversation keeps its build.** `agy`, Antigravity's client, stores the
  absolute paths of its config in each conversation, and resumes one whose
  config is gone without hooks and without a word. So the Antigravity launcher
  gives each build its own folder, `~/.<flavor>/<hash>`, whose link to the store
  is a Nix GC root. It does not start `agy` when it cannot make that root.

## Consequences

- A new vendor is `backends/<vendor>` and `adapters/<vendor>.nix`;
  `frontend/` does not change. A backend that reads its config from the
  store, as OpenCode does, has no `link/` or `load/`. Antigravity reads it from
  the store too, through the build's link. Its `launch/` is both `link/` and
  `load/`.
- An old Antigravity build stays on disk until the user deletes its folder: only
  the user knows which conversations are done.
- Claude Code's `#` memory writes and hand-edits to `~/.claude/CLAUDE.md` are
  lost at the next launch. Per-repository rules belong in a project's own
  `CLAUDE.md`, which still stacks on top.
- `load/applies.nix` says when each written file reaches a running session
  (`Live | NextSession | Restart`) and is checked, but nothing acts on it yet.
- `.claude/rules/agents-*.md`, `claude-code-*.md` and `qa.md` hold the
  working detail, one rule per folder.

## Considered options

- **One stable link to the newest Antigravity build.** Rejected: the last launch
  would change the hooks and texts under every open conversation.
- **One profile per host.** Rejected: hosts share most of a setup, so each
  would repeat `base`. A host picks flavors, and a flavor lists profiles.
- **Last-writer-wins merge.** Rejected: the list order would become a hidden
  setting.
- **The frontend writes each vendor's instructions file.** Rejected: no
  filename fits every vendor, so the shared layer would be vendor-shaped while
  claiming not to be.
