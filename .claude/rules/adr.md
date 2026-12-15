---
paths:
  - "docs/adr/**"
---

## ADRs (`docs/adr`)

An ADR holds only the decision as it is today. The shape and the template:
[ADR-FORMAT.md](../../programs/agents/skills/custom/domain-modeling/ADR-FORMAT.md).

- `# Title`, `## Context`, `## Decision`, `## Consequences`, then
  `## Considered options` only for a rejected option still worth knowing.
- Present tense. No Status, no History, no "supersedes", no dates.
- A changed decision overwrites its ADR: same number, same file.
- A dead decision is deleted, and its line leaves ADR 0. A merged one is
  deleted too, and the ADR it joined absorbs its text.
- ADR 0, `docs/adr/0000-index.md`, lists every ADR as
  `- [Title](NNNN-slug.md)` and names the next number. Adding, retitling or
  deleting an ADR updates it in the same change.
- Never reuse a number, even a deleted one (Nygard): an old link must never
  point at a different decision.
- The code wins over `VISION.md` and the ADRs, and `.claude/rules` win over
  the ADRs. On a conflict, fix the ADR.

This deviates from Nygard, who keeps a superseded ADR with a Status. Git
keeps the history, the code is the truth, and an agent must read one current
truth.

`just adr-refs` runs `checks.adr-refs`. It fails on any of these:

- a reference to a missing ADR
- an ADR missing from ADR 0
- two ADRs with one number
- an ADR 0 with no `Next number: NNNN` line, or one not above every ADR
- a Status line, a History heading or a "supersedes" line in an ADR

It reads two reference forms, four digits each:
`ADR NNNN` (or a list, `ADRs NNNN and NNNN`) and a path to
`docs/adr/NNNN-slug.md`, from the root or from the file's own directory.
