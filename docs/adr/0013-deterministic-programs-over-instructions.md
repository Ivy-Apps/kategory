# Prefer deterministic programs over agent instructions

## Context

An agent that follows an instruction pays for it on every run: tokens to read
it, turns to act on it, and a chance to get it wrong. A program is cheap and
fast, gives the same output for the same input, and is written once and used
many times. But a program can also get in the way of an agent.

## Decision

- **A program when the step is well defined.** Reading a diff, slicing it
  into an index and caching it is the same work every time, so `ctx diff`
  and `ctx delta` do it, not a paragraph of `git` commands an agent retypes.
  The instruction shrinks to one line naming the program.
- **An instruction when a program would get in the way.** A program must not
  limit the agent's flexibility or make it run a chain of commands to get
  what one plain command gave it. Then it stays an instruction.
- **Functional shape.** A `ctx` kind resolves its request against git, then
  builds a folder that is a function of its content-addressed key, cached
  under `/tmp/ctx`. Same key, same folder.
- **Claims are measured first.** A program that saves tokens is built only
  when session data shows a net saving over its complexity and risk. A rule
  for correctness follows the vision's principle
  [Text first, code once understood](../../programs/agents/VISION.md#principles).

## Consequences

- A new `ctx` kind, hook or script that saves tokens states the measured cost
  it removes. One for correctness needs no such number: it follows the
  vision's principle.
- `.claude/rules/agents-logic-ladder.md` refines this rule: it says which
  rung holds a rule that belongs in code.
- A strict review run limits the lead on purpose
  ([ADR 0026](0026-strict-review-runs.md)).

## Considered options

- **More `ctx` kinds: `orient`, `checks` and `ci`.** Rejected on measured
  data: each saved about $5-15 per 30 days, under 1% of an `/engineer` run,
  below the cost of another kind to keep.
- **A read-guard on `CLAUDE.md`.** Agents re-read the root `CLAUDE.md`
  though it is already in their context. A guard would be deterministic, but
  it would block the read `Edit` needs and reads of another revision. So it is
  one line in `programs/agents/instructions/lead.md` with those exceptions.
- **Instructions only.** Rejected: agents retype the same mechanical commands
  every run and drift on them.
