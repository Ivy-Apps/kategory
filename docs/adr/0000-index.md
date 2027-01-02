# Architecture decisions

ADR 0 is the index: one line per ADR, in number order.

An ADR holds only the decision as it is today. The code wins over `VISION.md`
and the ADRs, and `.claude/rules` win over the ADRs. The rule:
[`.claude/rules/adr.md`](../../.claude/rules/adr.md).

This deviates from Nygard, who keeps a replaced ADR with a Status: git
keeps the history, so a changed decision overwrites its ADR and a dead one is
deleted.

- [Two-layer typos allowlist, one layer deliberately unmanaged](0001-typos-two-layer-allowlist.md) - a committed `.typos.toml` CI sees, plus an untracked local layer for words that must not be disclosed
- [Deslop enforces the architecture, and adapters get their own layer](0008-deslop-enforces-the-architecture.md) - `just architecture` checks the import graph, so CI fails on a layering violation
- [Scripts get checks per technology](0009-tech-checks.md) - each check is `<tech>-<kind>`, and `just tech <tech>` runs one group
- [Mutation testing lists the changed lines no test protects](0010-mutation-testing.md) - `just mutation-diff` mutates only the lines a change touched
- [Agent config is a compiler: one vendor-free frontend, thin vendor backends](0011-agent-compiler.md) - `frontend/` is vendor-free; each `backends/<vendor>` only translates and installs
- [Prefer deterministic programs over agent instructions](0013-deterministic-programs-over-instructions.md) - a well-defined step is a program, not prose an agent retypes
- [A run is a pure fold over its event log](0014-pure-core-event-sourced-flow.md) - a command parses to an event, and a pure fold turns the log into run state
- [Hooks drive the `state` record; PR state comes from GitHub](0016-hooks-drive-the-state-record.md) - hook events record a run's progress, and GitHub is the truth for a PR
- [The agent flows follow a category model, checked by a Haskell `state`](0018-category-model-haskell-state.md) - small typed steps compose into flows, and every rule is a law with a test
- [The flow core: sums, cases, Elgot-shaped loops, step meters and effects](0020-flow-core-from-sums-and-elgot.md) - a flow is a term of sums, cases and loops, with Pick, Ask and Await in its type
- [An append-only event store with rebuilt projections](0023-append-only-event-store-with-rebuilt-projections.md) - one SQLite store per machine user; projections rebuild from the events; decode is total
- [A work graph folded from edits, one block for every kind of work](0024-work-graph-folded-from-edits.md) - one pure work graph serves tasks, slices, reviewers and roadmap items; a worker's status is a join, an item's standing is derived
- [A review's shards are reviewer slots on the work graph](0025-review-shards-on-the-work-graph.md) - one review core; shards are reviewer slots, and the review lead answers every question
- [A review run a user starts is strict](0026-strict-review-runs.md) - strictness derives from the start: no hatches, no dead ends, bounded respawn
- [Host modules get their own layer](0030-modules-layer.md) - `modules/<name>` holds a Home Manager module, reached through an adapter and exported as `homeModules.<name>`
- [Chief acts for the user across runs](0031-chief-acts-across-runs.md) - `/chief` answers, merges, ends sessions and closes issues under checks in code; an approval outlives small changes
- [The kernel is split by feature into ranks, and each feature into layers](0032-kernel-ranks-and-layers.md) - a module's name gives its rank, feature and layer; imports only go down
- [HERDR is the home of the factory, with no supervisor](0033-herdr-is-the-home-of-the-factory.md) - servers live in HERDR's tabs, are found by what runs, and are asked to end

Next number: 0034. Numbers are never reused.
