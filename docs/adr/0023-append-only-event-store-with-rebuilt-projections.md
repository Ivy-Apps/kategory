# An append-only event store with rebuilt projections

## Context

A run is a pure fold over its event log (ADR 0014). The log is the only
record of what happened, so it must outlive the binary that wrote it: a
renamed step or a removed event type must not make an older run
unreadable. Runs also link to each other: a child's question climbs to its
parent, and `state tasks` lists a run's children. So every run must be
found by its id, not by a path. Two processes may append to one run at
once.

```text
state command --append, one transaction--> runs, events, blobs   permanent, append-only
events        --decode, fold------------> trace                  pure
trace         --rows, same transaction--> projections            rebuilt, never written by hand
hook, listener --a request's counts-----> usage                  permanent, append-only, never folded
usage, projections --best row, its run--> v_usage                a view, resolved when read
```

## Decision

- **One SQLite store per machine user**,
  `$XDG_STATE_HOME/state/kernel-v2.db` (else
  `$HOME/.local/state/state/kernel-v2.db`), holding every run. An older
  `kernel.db` beside it is never opened.
- **Every connection** sets WAL mode, a 5 second busy timeout and foreign
  keys on. Readers never block the writer; a second writer waits.
  `synchronous = FULL`, or `OFF` only for the test suite's throwaway
  stores (the hidden `--store-durability unsynced`).
- **Every write is `BEGIN IMMEDIATE`.** A read-decide-append takes the
  write lock before it reads, and the pure fold decides inside the lock.
  So two processes never give two events the same seq. A batch's seqs
  follow the log's densely from 1: a duplicate or a gap throws, as a
  writer's bug.
- **Four permanent tables.** `events` is the only truth of a run: one row
  per event, its envelope as columns and its payload as `data`, one JSON
  object. `runs` is a write-once index of each run's first event, inserted
  in that event's transaction. `blobs` holds file content by sha256.
  `usage` holds one model request's token counts per source (`otel`,
  `hook`, `plugin`), unique on (`request_id`, `source`): a request sent
  again is a no-op. It is the one permanent table outside every run's log:
  hooks and the OTel listener write it, nothing folds it, and a row finds
  its run only when read. Triggers make all four append-only: UPDATE,
  DELETE and `INSERT OR REPLACE` abort. A wrong line is voided by a new
  event (ADR 0014).
- **The best-source law.** The view `v_usage` holds one row per request:
  its OTel row when one exists, else its hook's or plugin's, marked
  `estimated`. An explicit rank decides, so no row stored later displaces
  an OTel row, and the view is the same whatever order the rows came in.
  OTel reports no reasoning, so an OTel row takes the request's reasoning
  from its estimate's row. The run is resolved when read: a child run's
  lead's row goes to the child run whose `session_started` names its
  agent. Else an agent's row goes by its span's harness agent id. Its role
  and span always come from its own span. Else the row goes where the agent
  that spawned it is, one level up: the child run that agent leads, else the
  run of that agent's span. Else the latest root run whose session's
  events span the row's time, as runs of one session may overlap. Else the
  latest root run its session was in by then. The step is derived when read
  too. A lead's row takes its own run's step at the row's time, from
  `step_visits`, else the step that spawned it. A worker's row takes the step
  that spawned it, else its run's step at that time.
- **Token totals derive from `v_usage`.** No hook event carries a summed
  usage: an agentStop carries its `requests`, and a hand-back none. A new
  `span_ended` stores no tokens. `v_spans` sums each span's `v_usage` rows,
  else falls back to the totals an old `span_ended` stored, per span, since
  a run may straddle the change. A run's total is its spans' totals plus
  its lead's own rows plus the rows of its agents that no span binds. A
  run whose span ended with stored totals, from an old log, skips that
  last part, so no row counts twice. A span's context peak is not
  derived: a new span leaves it null. The old keys still decode, so no event version changes.
- **Harness token quirks live in one kernel module.** Each harness counts
  tokens its own way. `Facts.Usage.Data.Stored.Usage` normalizes every source to
  the OpenTelemetry GenAI conventions (input includes the cache, output
  the reasoning) and holds the harness event names. This deviates from the
  kernel's vendor-free rule (`.claude/rules/agents-kernel.md`) on purpose:
  one module owns the quirks, so the rows mean one thing whoever sent them.
- **The OTel listener.** `state listener` serves OTLP/HTTP logs on
  `127.0.0.1:4318`, the OTLP/HTTP default (`--port` for tests). Each
  `claude_code.api_request` record becomes one `otel` row.
  - **Loopback only.** It binds 127.0.0.1, so no other machine reaches it.
  - **No browser.** A web page may post to a loopback port. So any
    `Origin` header, or a `Host` other than `127.0.0.1` or `localhost` with
    this port, gets 403.
  - **JSON only.** OTLP says a server should take protobuf too. Claude Code
    sends JSON as configured, so protobuf gets 415. Gzip is read. Over
    16 MiB on the wire or 64 MiB inflated gets 413.
  - **One bad record drops alone.** A body that is not OTLP gets 400. A bad
    record is counted in `partialSuccess.rejectedLogRecords`, and the rest
    are stored.
  - **200 after the commit**, so a row is in the store once Claude Code's
    export returns.
  - **A newer schema stops it.** Its start opens the store as every command
    but `state wake ended` does: it migrates and rebuilds stale projections.
    Each batch's open still migrates but leaves the projections alone:
    `usage` needs none, and an old binary must not rebuild a newer kernel's.
    `state wake ended` opens the same way: an old session's sleeper polls it
    every few seconds and it appends nothing. A newer schema gets the
    batch 503, and the listener exits non-zero. Its next start runs the new
    binary.
  - **A taken port** makes it exit 1 with one stderr line naming the port.
  - **Six hours idle** and it exits 0: far above the lead's 31 minute wake
    sleep.
  - **Two start paths.** A host that imports `homeModules.state-listener`
    gets a systemd user unit that restarts it always. In claude-kategory, a SessionStart hook starts it detached,
    with an env scrubbed of tokens. A second start fails to bind and exits.
- **A file of our own.** The first migration sets `application_id`
  1263685196 (the bytes `KRNL`), and `user_version` counts the migrations
  applied. Open refuses a file with another `application_id` or a newer
  `user_version`, before it writes anything.
- **Each event type has its own `schema_version`**, from 1. A new
  optional key is no bump. A removed, renamed or re-typed key bumps the
  type's version and adds one total upcaster. A renamed type adds an
  alias. Upcasting runs at read time only: a stored event never changes.
  A new type or a bump adds its fixture under the kernel's
  `golden/events/<type>/v<N>.json`; an old fixture never changes. More
  payloads of a version sit in `golden/events/<type>/v<N>/<case>.json`.
  `golden/event-cases.tsv` beside them freezes every shape the kernel
  writes, one case per line. It is append-only: a new shape or a bump adds
  its lines, an old line never changes, and `kernel-accept` never touches it.
  Two narrow exceptions:
  - **A type that never reached main** and has no row in a real store may
    change its v1 in place, fixture and lines included. Both must hold.
  - **A version the owner drops** is read no longer, nor is any below it. A
    drop is one change:
    - `Dropped` with its reason replaces that version's upcaster in the
      type's chain. The step is never removed: its place holds the version
      number.
    - The fixtures and lines of that version and of each one below it go,
      each version with its own DROPPED entry in `golden/CHANGELOG.md` that
      says why. An entry excuses nothing while one of its samples is left.

    A stored row of such a version then decodes to `Unknown` with the
    reason. A drop leaves the stored tables as they are until they are
    rebuilt. The rebuild leaves such a run out, so only a command that
    names the run gives the reason.

  An optional key that changes what an older kernel's fold makes of the
  event is safe only beside a type that kernel cannot read. So
  `span_started`'s `continues` (an OpenTelemetry span Link to the span a
  resumed agent continues) is always followed by its `span_bound`: an older
  kernel reads that as `Unknown` and refuses to append to or resume the log.
  The key matters to the fold: a resumed reviewer's continuation works its
  slot again, and its end moves that slot, while an older kernel would
  count it as a fresh worker.
- **Decode is total.** Every row decodes to one of three cases:

  | Case | Meaning | The run |
  |---|---|---|
  | `Known` | an event this binary reads, upcast to its latest version | goes on |
  | `Retired {type, data}` | a type that left the domain; its decoder stays | goes on: the fold skips it |
  | `Unknown {type, schema_version, data}` | an unknown type, a newer or a dropped version, or a payload that does not fit | dump, reports and SQL read it; append and resume refuse, naming the seq and the type, and a drop's reason |

  A decoder is never deleted, but for a dropped version's. Without
  `Retired`, every old run holding a removed type would decode to `Unknown`
  and freeze.
- **Typed tables are projections**, replaced per run in the append's
  transaction from the fold's trace, and rebuilt whole at an open that
  finds them stale. They take no writes of their own, so dropping one
  loses nothing.
- **Three layers, each pure but the last**:

  ```text
  Domain  <-  Rows  <-  Effects/Impl
   pure       pure      IO, SQL only
  ```

  - The domain is the events and states the fold decides on
    (`Run/Event.hs`).
  - The rows are the database's shape: column codecs, one row type per
    table (such as `Engine/Store/EventRow.hs`), the shared DDL and triggers
    (`Engine/Store/Table.hs`), the alias table and upcasters
    (`Engine/Store/Upcast.hs`), the pure mapping between events and rows
    (`Run/Codec.hs`, which joins each owner's `Data/Stored/Codec`), and the
    projections' and reports' rows. A projection's rows are in the `View/Table`
    of the fact they show, or in `App/Store/` when they show the whole run.
    `App/Projections.hs` joins them.
  - `Engine/Store/Effects/Impl/` runs SQL on rows. It holds no row type and
    no mapping.

  Deslop's `the-store-knows-no-run` holds the store's imports, `Upcast` left
  out. `ArchitectureSpec` holds that `Effects/Impl/` declares no row type.
  Every mapping is pure, so round trips are property tests with
  no database.
- **Reading out never decodes a payload, but for one report, the search and `state show`.**
  - `state dump <run>` prints the raw rows: JSON Lines, one object per
    `events` row, every column but `position` a key and `data` as stored.
    `position` is SQLite's rowid alias, store-internal append order. The
    kernel reads it only to tell which runs moved since a read, and to list
    a search's rows in order, never in a fold. So dump never fails on a row.
  - `state sql "<select>"` and `state report` read on a second,
    read-only connection that can neither write nor attach a database.
    `state report review` is the exception: a verdict is a fold's answer, so
    it replays the log of one review run and fails when it cannot read it.
  - `state show --find` is the other exception: a run's texts are in its
    payloads. It decodes the events that hold texts, and replays the runs it
    lists for their status. It skips and counts a run it cannot read, so it
    never fails on a row. It ranks the texts in a full-text index of an
    in-memory database of its own, so neither they nor the words touch the
    disk.
  - `state show <run>` and its parts are the last exception: they decode the
    whole log of one run, and refuse a run with a row they cannot read. A log
    that no longer replays still prints, its status told as far as it goes.
  - The self-improve analyzer opens the store read-only.

The log laws and their tests:
[CATEGORY-THEORY, Log](../harness/CATEGORY-THEORY.md#log).

## Consequences

- A stored event is read by every later binary, as `Known`, `Retired` or
  `Unknown`. A log replays until the owner drops a version it holds.
- An `Unknown` event freezes its run until a binary that knows it is
  installed. A dropped version freezes it for good: no newer binary reads
  it.
- The store is per machine user: runs on another machine are not linked.
- Two writers serialise on the one write lock. A run appends a few events
  per command, so the wait is short.
- A session idle over six hours, or whose listener died, stores only its
  estimated hook rows until its next start: Claude Code does not retry a
  refused connection.
- Another collector on port 4318 means no `otel` rows. A second copy of
  the listener cannot tell it from its own.
- Port 4318 is one per machine, not per user. On a host shared by several
  users, the first user's listener holds it. Another user's Claude Code then
  sends its request records, sessions and usage, to that listener, which
  stores them in the wrong user's store. A shared host is a known gap.
- A file snapshotted into `blobs` by mistake is removed by hand: drop
  `blobs_no_delete`, delete the row, recreate the trigger.

## Considered options

- **One wire version for the whole log, refusing older logs.** Rejected:
  one bad line hides a whole run, and a rename makes every older run
  unreadable.
- **Migrate stored events in place.** Rejected: it edits facts. Upcasting
  on read keeps every stored byte and gives the same events.
- **Row types and mappings inside `Effects/Impl/`.** Rejected: the
  mappings would need a database to test. Outside it they are pure.
- **A JSONL file per run, with a lock file.** Rejected: linking runs by
  path breaks when a worktree moves, listing a run's children means
  scanning every notes directory, and the lock would be ours to get right,
  where SQLite's is tested.
