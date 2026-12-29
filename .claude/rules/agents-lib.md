---
paths:
  - "frontend/instructions/**"
  - "frontend/lib/**"
---

## Agents: instructions and laws

### Instructions

- `instructions/agent.md` - what every agent gets, subagent roles included.
  What only a subagent needs (asking its caller, hand-back, its context
  budget) is in `roles/shared/common.md`, the base profile's `forRole`, so a
  lead never reads it.
  The agent leading a session gets `lead.md` and the `engineer` role's topics
  (`topics` in `default.nix`): the engineering fragments, `checks.md`,
  `fuel.md`, `fuel-lead.md`, `glossary.md` and `state-lead.md`.
  `checks.md` (the one Checks block) is also in the roles that run
  checks: the builders (`shared/building.md`'s roles), `checker`, `spike`,
  `qa-runner`, `engineer` and `review-lead`. `fuel.md` is also in the roles
  with Fuel rows (`fuelSkills` in `default.nix`): `engineer`, `researcher`,
  `refactorer`, `review-lead`. `fuel-lead.md` (the run rules: Confirm, skips,
  `extend`) and `state-lead.md` (the lead's run log: decisions, gaps) are also in
  `engineer`, which runs a flow. `glossary.md` (the harness's terms) is also
  in the leads, `engineer` and `review-lead`, and in no worker: a worker's
  own prose defines the terms it uses (`shared/building.md` defines Slice).
  Plain committed markdown.
- The engineering instructions are four fragments in `topics/`, and
  `flows/steps.nix` nests them into sets. `apps/agent-context/contexts.lock`
  says who gets each.
  - `engineering.md` - simplicity, principles, asking, claims, reading code.
  - `path-rules.md` - read a range with Read, so path rules load. It has no
    heading: it is the last bullet of `engineering.md`'s Reading code.
  - `structure.md` - structuring code.
  - `coding.md` - domain modeling, coding style, testing, finishing a diff. Its
    `@tests@` becomes the store path of `topics/engineering/tests.md` through
    `replaceVars`.
- `topics/fuel.md` holds no rows: the kernel is the only place a Fuel
  changes a step. A lead's rows (engineer, 10x, architect, upgrader, fleet) are
  printed by `state next` and `state resume` at its run's Fuel. A worker's
  (researcher, refactorer, review-lead) are pasted into its role from
  `state render fuel --role`, which prints a table only for these.

### Laws (`lib/`)

- `instructions.nix` - the instructions monoid. `mkFragment { layer; file; }` is
  one file at a layer: `agent < context < role < topic`; an unknown layer
  throws. A file Nix generates also names its `source`, the committed file it
  is made from. `mkInstructions { forAll; forLead; forRole; }` holds three ordered
  sets, `append` concatenates each keeping the first occurrence, `empty` is its
  identity. `renderLead` gives the lead `forAll` and `forLead`, `renderRole` a
  role `forAll`, `forRole` and its own fragments, both sorted stably by layer.
  `renderLeadBeside` gives the lead's render minus what a role's render holds,
  for a root session running as a role that leads a flow; `default.nix`'s
  `renderLeadByRole` keys it by every such role. `ordered` gives the same
  three as fragments, for the manifest. `roleStart` is what a role starts
  with: its texts, then the skills it preloads.
  `default.nix`'s `holds` check holds the law per file of its table: a role's
  render holds the file once if the role is a holder, else never, the
  lead's render once iff the row says so, and a lead role's render with its
  lead file once if either does. Rows: `common.md` (every role, no
  lead), `glossary.md` (the leads), `checks.md` (`edit` roles, the leads,
  `checker`) and `fuel.md` (the `fuelSkills` roles), the last three also in
  the lead.
- `profile.nix` - the profile monoid. `mkProfile` throws on an unknown field, or
  a skill or MCP server not in its catalog. `append` unions lists keeping the
  first occurrence, appends instructions, and **throws when one key gets two
  different values**, never last-writer-wins. `empty` is its identity, `fold`
  appends a list.
- `passes/dedup.nix` - a guard, not a transformer: it throws if a folded profile
  still holds a skill twice or one file at two layers, across all three sets.
- `passes/modes.nix` - a guard: it throws if a skill, role or instructions
  file holds a Fuel table row, a `<level>:` branch or a
  self-activation phrase. The `fuelSkills` files may hold the rendered
  header line only; `kernel/rendered.nix` fails a table in a lead's.
- `passes/sections.nix` - a guard: a prompt file is read whole, so it throws if
  a role, skill, instruction, profile or `flows/steps.nix` says to read only a
  section of one, or an allowlist entry (`{ file; phrase; task; }`) is stale.
- `passes/skill-reads.nix` - a guard: it throws if a profile's prose reads
  `~/.claude/skills/<name>/` for a skill not in base or that profile. A
  profile's readers are its fragments and its own skills; the shared prose
  (`instructions/`, `roles/`, `flows/`) and base's skills are base's, so they
  read base's skills only.
- `passes/walk.nix` - the file walk over the roots the guards read.
- `passes/owned.nix` - a guard: it throws if a rule's fingerprint phrase
  shows up outside its owner file, a banned phrase (an owner of null) shows
  up anywhere, kernel code included, an allowlist entry's phrase left its
  file, or an owner lost its phrase. Phrases match case-insensitively across
  line breaks. The guard limits are owned phrases built from
  `hooks/guards/limits.nix`, so the prose follows the guards.
- `passes/glossary.nix` - a guard: it throws naming each seed term
  `topics/glossary.md` has no `**Term**:` entry for.
- `passes/budget.nix` - the agnostic size budget (`agents-frontend.md`).
- `role.nix` - `mkRole` throws on any unknown field, capability, operation,
  tier, effort or cache: a backend's format may ignore a misspelled field, and a dropped
  tool list would widen a role. `partsOf` lists how a `role.md` text breaks
  the role shape (`agents-roles.md`); its check runs it over every role.
- `derive.nix` - derived roles, stage A (#351 section 8): a role's
  capabilities, skills, operations and prose are the union of its rows in
  `flows/steps.nix`, its `steps` and `offFlow` work; `engineer` and `review-lead` preload only the prose
  every step needs. Its check holds the laws `derived_role_holds_every_step_need`,
  `derived_role_holds_nothing_else` and `derived_equals_recorded_golden`. The
  last compares capabilities, skills and operations with `roles/golden.nix`;
  the check `agent-context` pins the texts, in
  `apps/agent-context/contexts.lock`.
- `merge.nix` - keyed sets as a union where one key holds one value: two
  values a predicate calls unequal throw, naming each conflict.
- `targets.nix` - what a setup places under `$HOME`, target path to store
  path. Backends combine parts with its `fold` only; one target claimed by
  two sources throws.
- `manifest.nix` - which texts exist, which agent gets which, and which files
  each flavor installs, as one value of strings. A backend tags each file it
  installs with a `holds` value. A row without one, a text whose source is
  outside the repo, or two values for one flavor, name, text or installed
  path throws.
- `throws.nix` - for a check: whether forcing a value all the way throws.
- `mcp.nix` - MCP without a wire format: `mkLocal`, `mkRemote`, `selectServers`
  (an unknown name throws), `availableServers` (a server whose secret the host
  lacks is dropped silently) and `provided` (the same for secret files).

`default.nix`'s `fold` runs the profile `fold`, the dedup guard, then narrows
to this host's `secrets`: `mcp` and `secretFiles` hold paths.
