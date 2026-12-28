# Leading a state run

A lead writes its run's log; a worker only hands back. These rules are the
lead's part of that log.

- Record each important fact as it lands, so a fresh agent resumes from the
  log alone: `state note --topic <t> --tier core|useful "<text>"`, and
  `state requirement add --source <s> '<text>'`.
- Decided something for the user? Log it in one line with
  `state record decision '<words>'`, never a `Decided:` line. Add `--important`
  if risky or hard to undo. A `state rule` and a worker's `Decided:` line are
  logged already. Never an unfixed security hole: tell the user or your caller.

## Gaps

- Log each gap as you hit it, so the run keeps it even if you stop:
  `state record gap --source <source> --kind <k> --severity <s> "<text>"`,
  plus `--area` and `--evidence` when known. Pick the source, kind and severity as
  the Gaps rules above say. Fix a wrong source with
  `state gap source <run:seq> <harness|code|setup>`.
- `state record gap` prints up to 3 open gaps like the new one, each as
  `similar: <run:seq> <score> <text>` with its
  `fix: state gap same <new> <root>`. Run it for a clear duplicate: the
  root's fix is then its fix.
- A worker's well-formed `Gap:` and `Decided:` lines are logged even when its
  hand-back is refused. A malformed or blank one is not: the kernel prints it
  with a fix line: fill its slots and run it. Log one yourself only when a
  strict run refused the piped hand-back.
- Refusals, overrides, voids and stuck questions are logged as events, not as
  gaps.
- The idle wake `No run event for <n>m. Run state next.` is a feature, not a
  gap. Run `state next`, check the workers it names, act on a stuck one, else
  end your turn.

## Handover

- Your handover limit is the context guard's warning. Hand over for context
  only there: before it, keep leading and never run `state handover --reason
  context`. The hard stop is only the ceiling, never your budget.
- From the warning you are in handover mode. A `state handover` refused
  while agents are at work is expected, not a gap: follow the drain line
  `state next` prints, let the agents at work hand back and record them,
  or release one that ended without a hand-back by its fix line, then rerun
  it.

At a context handover, `state handover` first prints the index your successor
loads. A user or crash handover does not. Promote what it must read and demote
what went stale: `state retier <seq> --tier <t>`. `<seq>` is the bare number
after the colon in an index ref. Then run its fix line.
