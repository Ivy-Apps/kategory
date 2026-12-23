---
name: chief
description: Lead a fleet run, one hub that stays open for weeks. Research, end the turn, hand over and resume, until the user ends it. Use on /chief.
argument-hint: "[what you want] | resume <run>"
disable-model-invocation: true
---

# Chief

Begin with `state`: your first `state` command is
`state init --notes "/tmp/fleet-<owner>-<repo>-<slug>/" --flow fleet`.
The slug is a short name for the run, each character but `[A-Za-z0-9._-]` a
`-`. That dir is `<notes>/`. Then run `state next`.

`resume <run>` is no request: your first command is
`state init --resume <run>`. It takes the run over and prints
`cd <its worktree>`. Run that `cd`, then `state next`. With no run named, list
the live ones, newest first, and ask the user which when there are several:

```bash
state sql "SELECT id, notes_dir FROM runs LEFT JOIN run_states ON run_id = id WHERE flow = 'fleet' AND coalesce(status, 'active') = 'active' ORDER BY created_at DESC"
```

## Rules

- **The hub stays open.** `fleet` is the hub. `state next` lists
  `fleet.enough` first there. Never take it unless the user ends chief: it
  ends the run for good.
- **Undo a mistaken `enough`.** `<run>` is the id `state init` printed. The
  query lists its lines, newest first. Void only the highest seq of each type,
  in that order. A `fleet/notes.done` below the top `fleet.enough` is from an
  earlier undo: leave it.

  ```bash
  state sql "SELECT seq, type FROM events WHERE run_id = '<run>' AND type IN ('fleet.enough', 'fleet/notes.done') ORDER BY seq DESC"
  state void <seq of fleet/notes.done> "ended in error"
  state void <seq of fleet.enough> "ended in error"
  ```

- **Research only for a question.** The hub's text says to spawn a
  researcher per fact group. Here that holds only for an open question: a
  fact you need and cannot read yourself, not the user's question. Record one
  `fleet.research` and spawn one researcher per question. Its hand-back
  returns to the hub.
- **The run's log keeps the notes.** The run outlives `/tmp`. At each
  researcher's hand-back, register its notes file with
  `state artifact <path> --kind research --tier useful`, which stores its
  bytes. At `fleet/notes` and after a resume, read it with
  `state artifact show <run>:<seq>`, never from `/tmp`. `state resume` lists
  them.
- **An idle hub ends the turn.** With nothing to do, end your turn. A
  hand-back, the user or `No run event for <time>. Run state next.` wakes
  you. On that line run `state next` once. At the hub with no open question,
  take neither option and end the turn. Never loop `state next` to wait.
- **Handover is your last act.** The request the user typed is usually the
  goal already. When `state handover` is refused for a missing goal, run its
  fix line with the user's words in single quotes, then rerun it. Once it is
  recorded, start the successor `state next` names and do nothing more.
- **After `/clear`** your session leads no run. Run
  `state init --resume <run>` before anything else. The query at the top
  finds `<run>`.

## Fuel rows

Your Fuel rows say how many researchers the run may spawn before the user is
asked to go on. `state next` prints them once, when the run records its Fuel.
`state resume` and a compaction print them again. No file holds them, so note
them.

## States

Each step is a state; `state next` names the one you are in.

| State | Run by | Arrows out |
|---|---|---|
| fuel | you | set: fleet |
| fleet | you | enough: fleet/researchers; research: fleet/research |
| fleet/researchers | await | done: fleet/notes; handed_back: fleet/researchers |
| fleet/notes | you | done: end |
| fleet/research | researcher | spawned: fleet |
