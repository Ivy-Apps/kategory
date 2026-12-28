# ADR Format

ADRs live in `docs/adr/` as `NNNN-slug.md`, four digits: `0001-slug.md`, `0002-slug.md` and so on. ADR 0, `0000-index.md`, is the index.

Create the `docs/adr/` directory lazily: only when the first ADR is needed. Write ADR 0 with it.

A repo whose own written rules set another ADR process follows those rules.

## Template

```md
# {Short title of the decision}

## Context

{The forces at play today.}

## Decision

{What we do, in present tense.}

## Consequences

{What follows from it, good and bad.}
```

Each section can be a sentence or two. The value is in recording *that* a decision was made and *why*, not in filling out sections.

One optional section goes last: **Considered options**, only for rejected options still worth knowing.

## One current truth

An ADR states the decision as it holds today.

- Write in present tense. No Status, no History section, no "supersedes" line, no dates.
- A changed decision overwrites its ADR in place: same number, same file.
- A dead decision is deleted, and its line leaves ADR 0.
- A merged decision is deleted, and the ADR it joined absorbs its text.
- When an ADR and the code disagree, the code is the truth: fix the ADR. The repo's path rules (such as `.claude/rules`) also win over an ADR.

This deviates from Nygard on purpose. Nygard keeps a superseded ADR with a Status. We delete and overwrite instead: git keeps the history, and an agent must read one current truth.

## ADR 0, the index

`docs/adr/0000-index.md` lists every ADR, one relative link per line, then the next free number:

```md
# Architecture decisions

- [Postgres for the write model](0001-postgres-for-write-model.md)

Next number: 0002.
```

Relative links let a link checker catch a deleted ADR. Adding, retitling or deleting an ADR updates ADR 0 in the same change.

## Numbering

Take the next number from ADR 0, then raise it there. Never reuse a number, even a deleted one (Nygard). An old link or commit must never point at a different decision. With no ADR 0 yet, take the highest number git ever saw under `docs/adr/`, deleted files included, plus one.

## When to offer an ADR

All three of these must be true:

1. **Hard to reverse**: the cost of changing your mind later is meaningful
2. **Surprising without context**: a future reader will look at the code and wonder "why on earth did they do it this way?"
3. **The result of a real trade-off**: there were genuine alternatives and you picked one for specific reasons

If a decision is easy to reverse, skip it: you'll just reverse it. If it's not surprising, nobody will wonder why. If there was no real alternative, there's nothing to record beyond "we did the obvious thing."

### What qualifies

- **Architectural shape.** "We're using a monorepo." "The write model is event-sourced, the read model is projected into Postgres."
- **Integration patterns between contexts.** "Ordering and Billing communicate via domain events, not synchronous HTTP."
- **Technology choices that carry lock-in.** Database, message bus, auth provider, deployment target. Not every library: just the ones that would take a quarter to swap out.
- **Boundary and scope decisions.** "Customer data is owned by the Customer context; other contexts reference it by ID only." The explicit no-s are as valuable as the yes-s.
- **Deliberate deviations from the obvious path.** "We're using manual SQL instead of an ORM because X." Anything where a reasonable reader would assume the opposite. These stop the next engineer from "fixing" something that was deliberate.
- **Constraints not visible in the code.** "We can't use AWS because of compliance requirements." "Response times must be under 200ms because of the partner API contract."
- **Rejected alternatives when the rejection is non-obvious.** If you considered GraphQL and picked REST for subtle reasons, record it; otherwise someone will suggest GraphQL again in six months.
