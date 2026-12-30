---
paths:
  - "frontend/skills/**"
  - "kernel/**"
---

## Agent gaps

A **gap** is friction an agent actually hit with a flow, a skill or
`state`, not tech debt. A bug that makes agent runs harder counts;
refactors, DRY and large files do not.

- Record only a gap you are certain of. Record it with
  `state record gap --source <source> --kind <k> --severity <s> "<text>"`,
  never in a loose file; `state show` lists a run's.
- A worker writes a hand-back line per gap instead, on its own line after
  line 1: `Gap: <source> <kind> <severity> <text>`. The source says who
  owns the fix: `harness`, `code` or `setup`. A line without a valid
  source is not logged: recording the hand-back prints it with a
  `fix: state record gap --source ...` line.
- Severity: `blocker` you cannot go on, `slowdown` it cost time,
  `papercut` minor friction.
- `state record gap` prints up to 3 open gaps like the new one, each as
  `similar: <run:seq> <score> <text>` with its
  `fix: state gap same <new> <root>`. Run it for a clear duplicate.
- `state gap same <dup> <root>` links a duplicate to its root, across runs:
  the root's fix is its fix. The dup must be exactly open and the root not
  fixed or won't fix. A member shows its root's status, and its own
  `proposed`, `fixed` or `wontfix` is refused, naming the root. `state void`
  acts only on the run here: voiding the `gap_same` line undoes a link on
  one of this run's own gaps. A link on another run's gap stays.
- `state resume` lists the open gaps by `<run:seq>`. Run
  `state gap fixed <run:seq> --pr <url>` once the fix's PR is open, without
  waiting for the merge, or `state gap wontfix <run:seq> "<reason>"`.
- `state report gaps [--since <t>] [--run <id>] [--repo <owner/name>]
  [--json]` lists every run's gaps. Each JSON row holds `ref`, `run`,
  `repo`, `kind`, `source`, `severity`, `status`, `root` and `text`.
- Only [close-gaps](../../frontend/skills/custom/close-gaps/SKILL.md)
  picks which gaps to fix or close. An engineer marks `fixed` only the gaps
  its brief names that its PR fixes.

### Idle wake

The Stop hook's `No run event for <n>m. Run state next.` is a feature, not
a gap. It keeps the prompt cache warm. It also unsticks a lead that waits on
work that never finishes: CI, a subagent or a child run. On it, run `state next`,
check the workers it names, act if one is stuck, else end the turn. Never
log it as a gap.

### Other facts

A fact that is no gap takes its typed row first: `user_needed` the moment
the user must act by hand, `instructed` for the user's words verbatim,
`decision` for what you decided for the user.
`stopgap` comes last, only when no typed command fits.
`state record --help` says which row holds what.
