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
`cd <its worktree>`. Run that `cd`, then `state next`. With no run, ask the
user which first.

## Rules

- **The hub stays open.** `fleet` is the hub. `state next` lists
  `fleet.enough` first there. Never take it unless the user ends chief: it
  ends the run for good.
- **Undo a mistaken `enough`.** Void its two lines, the later one first. When
  `fleet/notes.done` is not recorded yet, void only `fleet.enough`.

  ```bash
  state sql "SELECT seq, type FROM events WHERE type LIKE 'fleet%'"
  state void <seq of fleet/notes.done> "ended in error"
  state void <seq of fleet.enough> "ended in error"
  ```

- **Research only for a question.** The hub's text says to spawn a
  researcher per fact group. Here that holds only when you have an open
  question. Then record `fleet.research` and spawn one. Its hand-back
  returns to the hub.
- **An idle hub ends the turn.** With nothing to do, end your turn. A
  hand-back or the user wakes you. Never loop `state next` to wait.
- **Handover is your last act.** Once `state handover` is recorded, start the
  successor `state next` names and do nothing more. It needs the goal:
  first run `state record instructed goal "<the user's words>"`.
- **After `/clear`** your session leads no run. Run
  `state init --resume <run>` before anything else.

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
