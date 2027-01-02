# Kategory

The words this repository uses for its products and for the parts of its
agents.

## Language

### Products

**The product**:
`claude-kategory`, the harness anyone installs with Nix. Said alone, "the
product" always means this one.
_Avoid_: for the software factory, which is the user's own

**The factory**:
`kategory-factory`, the part of the product that serves a user's repositories,
chief and admin to their phone, on their own machine.
_Avoid_: for the software factory, which is the user's own

**Served folder**:
A folder the factory keeps a server in: a repository, or the home of chief or
admin.
_Avoid_: entry, project

**The PR review product**:
The PR review pipeline, a GitHub Action that runs through OpenCode. Also "the
review product".
_Avoid_: the product

### Agents

The agents' own words (brief, slice, profile, tier and the rest) are their
own context: `frontend/instructions/topics/glossary.md`, which every
lead loads. It may use a word this file avoids.

**Flavor**:
A named wrapper binary around a single agent (`claude`, `claude-ts`,
`claude-web-ui`) that owns its own settings, skills, instructions and MCP
servers for the duration of a launch.
_Avoid_: profile, variant, mode

**Skill**:
A `SKILL.md` directory installed into an agent's skill directory, sourced either
from a pinned third-party set or from `frontend/skills/custom/`.

**Catalog**:
The declared set of things a flavor may draw from - MCP servers in
`frontend/mcp`, skills in `frontend/skills`. Naming something absent from a
catalog aborts evaluation. An MCP server whose secret the host does not pass
is silently absent instead.
_Avoid_: registry, list

**Hook**:
A vendor-free program an agent runs at a session start or around a tool call,
declared in `frontend/hooks` and attached by a profile. It reads one
event and returns allow or deny, context and rewritten input.
_Avoid_: guard (one kind of hook, in `frontend/hooks/guards`)

**Dispatcher**:
The frontend's one entry point per event that runs that event's hooks in order
and folds their results, so every backend runs them the same way.
