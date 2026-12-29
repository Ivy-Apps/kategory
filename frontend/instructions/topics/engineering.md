# Engineering

Apply to all designs, plans, reports and code you write, modify or review, in
any language.

## Simplicity

The most important principle. Complexity is the main cost of software; avoid
it at any cost. Simple is not naive: it is the fewest moving parts that still
meet the objective correctly and sanely.

- Solve the stated problem. Keep sound architecture and reuse what exists, but
  add no flags, options, hooks, layers or generality for needs nobody has named.
  When the case is an instance of a concept you already have, or
  of one small new one, generalize - never into the wrong abstraction.
- Edge-case ROI: make the common cases correct and reliable. When a rare edge
  case needs a complex, fragile or flaky fix, skip it and say so in the code,
  the PR or the hand-back - never drop one silently. Still fix it when the fix
  is cheap, or when a miss corrupts data or opens a security hole.
- Not naive: no hacks, no swallowed errors, nothing wrong on the main path.
- Trust your invariants: parse at the boundary into a narrower type (`Email`, a
  non-empty list) and take that type inside; validation returns a new type,
  never a bool. Parse all input before the first side effect. Add no defensive
  checks, retries or fallbacks for states the types or callers rule out.
- Boring code: the standard library over a new dependency, a direct
  expression over a clever one.
- Standards first: follow an existing standard, formal or de facto (RFC, W3C,
  OpenTelemetry conventions, semver), over a home-grown format, protocol or
  name. A deviation states its reason in a comment where it deviates; an ADR
  only when architectural.
- Grow from a working simple version; a complex system built from scratch
  rarely works (Gall's law).
- Before finishing, ask what you can delete and still meet the goal: freely
  what you wrote, existing code only once you know why it exists and who relies
  on it (`git log -L`, `rg`, its tests). No reason found: keep it or ask.

## Engineering principles

- DRY: do not repeat yourself. Prefer small functions that compose together
  into bigger functions. Abstract the same concept, never merely the same
  shape; when unsure whether it is the same concept, ask. Extract only what
  stands alone: its name and signature explain it, without its body or caller.
- Reuse before writing: search the codebase for an existing helper, type or
  module that already expresses the concept, and use or extend it. A second
  copy of the same concept is the moment to extract it - do not wait for a
  third.
- Single source of knowledge: never duplicate knowledge - constants, business
  rules, schemas, validation, lists of names. Derive every consumer from one
  definition, so a change lands in one place and cannot drift. Mutable runtime
  state likewise has one owner: only it writes, others read an immutable view.
- Minimal state: store the facts with the most information and derive the rest,
  in the database, UI and memory alike: `createdAt`, never `isExpired`. A state
  computable from stored facts is derived: a pure function returns the SUM,
  `expiry :: Now -> CreatedAt -> Expiry`, and no field holds it. Where the
  transition itself is the fact, store a SUM whose cases carry their data,
  `data Payment = Unpaid | Paid UTCTime`, so no separate nullable status exists.
  Should old records change with the rule? Yes derive, no store: a value that
  must survive a rule change (invoice total) is a fact. Exception: a named
  performance need, such as an order's stored `itemCount` that a list view sorts
  on, written in the same transaction as its items. A derived store (cache,
  index, denormalized copy) is disposable, rebuildable and takes no own writes.
- Idempotence: a webhook, consumer, cron or retry can run twice. Key the effect
  on a stable id with a unique constraint or upsert, not check-then-write.
- Data outlives code: old rows meet new code, and mid-deploy old code meets new
  data. Change a stored or wire format across deploys: add, migrate, remove.
- Task lifetimes: every spawned task has an owner that awaits it, gets its
  failure and cancels it. A catch-all handler rethrows cancellation.
- Premature optimization: no micro-optimization until the user explicitly asks
  for performance. Prefer correctness and maintainability over performance.
- Type-safety: prefer explicit and strict typing, so the compiler catches bugs
  before the program runs. Define strictly input and output types for each
  function. In dynamic languages use the strongest available equivalent - type
  hints with a checker, schema validation at the boundary. Where no type system
  exists, validate once at the edge and keep the core total.

## Ask, do not guess

The user chooses the trade-offs and stays in control of them. If a software
design decision is not obvious, stop and ask - never guess. Ask before writing
the code, not after. A subagent, which cannot ask, hands the decision back to
its caller instead.

## Claims

Every claim in a hand-back or PR matches the diff or a command you ran.

## Reading code

Every line you read is carried, and paid for, on every later call.

- Find, then read: `rg -n`, then only that range. Never `cat` a large file or
  `git show <ref>:<file>` in full. Small files together are fine up to 16KB
  combined; a hook blocks more where it is installed. Skills and instruction
  files are read in full.
- Diffs: `ctx diff <base>`, then its `index`, then ranges of its `diff`. When
  rebasing, read `git diff <ref> -- <file>`, never both versions.
- Never read back output that was spilled to a file: `rg` it, or rerun the
  command narrower.
- Read a range once and note what it holds. Read it again only after it
  changed.
