# A work graph folded from edits, one block for every kind of work

## Context

Four kinds of work are ordered by what each needs: a 10x's tasks, an
engineer's slices, a review's reviewers and a roadmap's items. The first
three fan out to workers, and need the same block: nodes, "after" edges, a
status per node, workers sent to the ready ones, and an await that ends once
all are settled. A roadmap item has no worker here: it needs the nodes and
the edges alone. Series `:>` and `parallel` in the flow
core (ADR 0020) cover chains and antichains, but an N-shaped plan is not
series-parallel, so it needs a ready-set scheduler.

```text
edits   --fold-->    graph P
records --join-->    status s
(P, s)  --ready-->   the nodes to send a worker to
(P, s)  --settled--> the await may end
```

## Decision

- **One pure, generic module.** `Engine/Plan/Work.hs` is the work graph.
  Each kind lives in the feature that owns its state:
  `Facts/Workgraph/Logic/Task.hs` (the 10x task),
  `Facts/Workgraph/Logic/Slice.hs` (the engineer's slice),
  `Facts/Review/Logic/Evolve.hs` (the review's slot) and
  `Facts/Roadmap/Data/Derived/Roadmap.hs` (the roadmap's item). It is not
  named Graph: `Engine/Graph/Graph.hs` is the flow's graph.
- **What varies by kind is a `Kind` record.**

  | Field | What it is |
  |---|---|
  | `noun` | what one node is called: `task`, `slice`, `reviewer`, `item` |
  | `workers` | the roles sent to a node |
  | `runsAs` | `AsChildRun {retries}` (a child run per worker, task) or `AsSpan {respawns, perPlan, inFlight}` (a subagent span, slice and reviewer), or `()` for a kind with no worker (item) |
  | `key`, `after`, `buildsOn`, `withAfter` | a node's id, the nodes it waits on, the ones it builds on without waiting |
  | `childNode` | the node a child run took |
  | `settles` | when a status ends the await, as a `Settling` |
  | `finishedAs` | how a node settles once its worker finished with no status |
  | `enables` | the statuses that free the nodes waiting on it |
  | `releases` | `OnDone`, or `OnDoneOrDrop`: a drop frees its dependents too |
  | `seed` | the nodes every plan starts with |

  A span kind's caps come from `runsAs`: live nodes per plan by Fuel,
  workers per node (`PerVersion` retries and successors, or
  `MaxAttempts n` in all), and workers in flight. A child-run kind's cap
  is its retries by Fuel. The values are in
  [GUARDRAILS: Fuel and caps](../harness/GUARDRAILS.md#fuel-and-caps).
- **Settled is a `Settling`, not a plain set**, since whether a status
  ends the await can hang on its workers:

  | Case | Settled when | Task status |
  |---|---|---|
  | `Aside` | always; a new worker clears it | Parked |
  | `OnceIdle` | no worker of it runs | in review, kept, delivered |
  | `OnceReleased` | no worker of it runs, but one whose agent the lead released; a handed-over or restart-lost agent still holds it | merged |
  | `Open` | never: the lead still has work on it | a round |
  | `Awaited` | never; no new worker is sent while its latest one is finished | in CI |

- **The graph is a fold of its edits.** `Edit` is `Add`, `Change`,
  `Depend` or `First`, which moves a node to the front; `edit` returns the
  new graph or a `Refusal`. A cycle
  (`Data.Graph` SCCs), an unknown node, a duplicate id or a dropped id is
  refused, and each refusal prints `fix:` with the command to run. A drop
  is the runner's (`dropChild`, `dropSpan`, `dropNode`), since
  what keeps a node from leaving depends on how its worker runs. Each edit rides an event of its
  kind, such as `task_added`, `task_changed`, `task_base_changed`,
  `task_dropped` and the `slice_*`, `reviewer_*` and `shard_*` ones. The
  roadmap's are `roadmap_item_added`, `roadmap_item_changed`,
  `roadmap_item_dropped` and `roadmap_item_moved_first`.
- **Any run edits the roadmap, chief alone reports on it.** Any run may log
  the item edits and an item's PR. What chief did about an item, such as
  parked it or left its PR open, and what its watch saw of a PR, are logged
  in chief's own run alone. `loggedBy` in `Facts/Roadmap/Logic/Writer.hs`
  names the writer of each event, and the run's fold refuses the others.
- **A run takes another run's items by copying them.** `take` adds each new
  item to the roadmap here, all or none. An item already here stays as it is.
  The other run's log is only read.
- **Tombstones.** A dropped node's id stays in `dropped`, so it is never
  reused. A node is not dropped while a worker is at work on it or a live
  node builds on it.
- **Status is a join keyed by (node, revision).** `record` writes a
  `Mark` with the event's seq as its `Stamp`; the later stamp wins. This
  is a last-writer-wins register, a standard state-based CRDT join. So a
  record twice equals once, and a hook's record and the lead's are one.
  The 10x task's revision is its round. Merged is still absorbing: a
  later move is a refused edit, not a join rule.
- **A roadmap item has no recorded status.** Its graph's status type is
  `Void`. Where an item stands is derived from the log and from how its
  sessions ended, by `standings` in `Facts/Roadmap/Logic/Standing.hs`. Chief's
  autonomous mode is no input of it, so the mode never changes which items are
  ready.
- **Ready and settled are pure.** `ready` is the live nodes not settled,
  not `Awaited` past a finished worker, free of a worker, and each node
  they wait on enabled (GitHub Actions' `needs`). `settled` holds when
  every live node is settled. Neither does IO.

### Laws

Each is a hedgehog property in
`kernel/engine/tests/Engine/Plan/WorkSpec.hs`. A kind's notes keep their
join law beside their own type.

| Law | Rule |
|---|---|
| Replay | edits fold to the nodes and refusals a plain model of nodes, edges and tombstones gives; records joined in any order give one status |
| Idempotent | a record joined twice equals it joined once; so does a node moved first |
| Moved first | the node leads, and the others keep their order |
| Ready | a live node is ready exactly when it may start and each node it waits on enables |
| Join | the await ends exactly when every live node is settled |
| Antichain | with no edges, every live node that may start is ready at once, as `parallel` |
| Acyclic | no edit sequence stores a cycle; an edit is refused exactly when it would close one |

## Consequences

- A new kind of work is a new `Kind` value, not a new scheduler.
- A new edit needs its event and command before agents can make it.
- Old logs replay: the join by seq gives the same state whatever order
  the records came in.

## Considered options

- **A new core constructor for DAGs.** Rejected: `parallel` plus run data
  already covers any poset.
- **One noun ("task" or "node") everywhere.** Rejected: "task" clashes
  with 10x tasks, "node" is too abstract for small models. Each kind
  names its own.
- **A strict status order as the join.** Rejected: it refuses moves the
  10x makes, such as a parked task reset on respawn.
