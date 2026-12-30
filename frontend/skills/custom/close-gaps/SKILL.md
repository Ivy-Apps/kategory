---
name: close-gaps
description: Sweeps the agent gaps recorded in the state store. Researches each open gap and the week's token use, closes the gaps that need no work, builds the proven clear wins in one PR, and asks the user only about trade-offs and bigger wins. Covers the harness gaps in the harness repo and the code and setup gaps of the repo it runs in. Use when the user asks to close, sweep or fix the recorded agent gaps.
disable-model-invocation: true
argument-hint: "[Fuel: low|balanced|max]"
---

# Close gaps

Load the `architect` skill with the Skill tool. Its args are `close the agent
gaps, Fuel: <level>`, the level from `$ARGUMENTS`, `max` if empty. Follow it,
with the steps below. The notes slug is `close-gaps-<yyyy-mm-dd>`.

Until step 6, ask the user nothing, not even `roadmap.md`'s confirmations.

`<repo>` is what `gh repo view --json nameWithOwner -q .nameWithOwner` prints.

**Gap writes.** A `state gap` write locks the store for seconds. Run each batch
as one background task and wait for its end. The task is a loop, one gap at a
time. It logs each finished command in `<notes>/gap-writes.log`, skips the logged
ones and stops at a non-zero exit. Then fix the refused command and rerun.

## 1. Scope, reconcile, repair sources

1. **Reconcile.** Run `state gap fixed <run:seq> --pr <url>` for each row:

   ```bash
   state sql "SELECT run_id || ':' || id, fix_pr_url FROM gaps WHERE status = 'fix_proposed' AND fix_pr_url LIKE 'https://github.com/<repo>/pull/%'"
   ```

2. **Log again** each gap whose PR closed without a merge:

   ```bash
   gh pr list --state closed --search "is:unmerged" --limit 1000 --json url -q '.[].url' > <notes>/unmerged.txt
   state sql "SELECT g.fix_pr_url, g.run_id || ':' || g.id, g.source, g.kind, g.severity, g.text FROM gaps g WHERE g.status = 'fixed' AND NOT EXISTS (SELECT 1 FROM gap_evidence e JOIN gap_evidence p USING (run_id, gap_id) WHERE e.event_run_id = g.run_id AND e.event_seq = g.id AND p.url = g.fix_pr_url)" | grep -wFf <notes>/unmerged.txt
   ```

   Record each as a new gap, as your instructions say, with these values and
   `--evidence <old run:seq> --evidence <closed PR url>`.
3. **Read the scope,** the open gaps this repo owns. Leave every other gap.

   ```bash
   # Only in the harness repo, which holds kernel/kategory.cabal
   state report gaps --json | jq '.gaps[] | select(.source == "harness" and .status == "open")'
   # In every repo
   state report gaps --json --repo <repo> | jq '.gaps[] | select(.source != "harness" and .status == "open")'
   ```

   Act on roots only, the rows whose `root` is their `ref`.
4. **Repair sources.** For each `harness` root that a repo's code or setup owns:
   `state gap source <run:seq> <code|setup>`. Then read the scope again.
5. **Read the notes of earlier sweeps:**

   ```bash
   state sql "SELECT n.run_id, n.text, (SELECT group_concat(json_extract(e.data, '$.item'), ' ') FROM events e WHERE e.type = 'roadmap_item_dropped' OR (e.type = 'roadmap_pr_seen' AND json_extract(e.data, '$.seen.kind') = 'merged')) AS ended FROM notes n WHERE n.topic = 'close-gaps'"
   ```

   - `waits <item>: <run:seq> ...`: skip these gaps, unless `ended` names the
     item.
   - `saving <pr url>: <claim>`: if that PR merged over a day ago and has no
     `measured` note, measure it again. Note `measured <pr url>: <result>`.

Write each such note with `state note --topic close-gaps --tier useful "<note>"`.

## 2. Research, in parallel

- One finds where the week's tokens went: `state report usage --window week
  --by role,step,model`, `state report friction`, and transcripts by script.
  It never prints a message body.
- The others take the open gaps in packs, one theme each.
- Each writes its notes file as it goes. Each root gap or saving gets one
  verdict with a short reason: **no work**, **clear win** or **decision**.
- Once all hand back, you link the gaps that name one friction to any one of
  them: `state gap same <dup> <root>`, before the root closes.
- Record the facts worth keeping as `state note`s.

Every researcher's brief, here and in step 3, holds Privacy and these traps:

- Check a week's average for one burst that earns it all.
- Never start a coding agent with the real login, run the relay outside a Nix
  build, or call tmux without its own socket.

## 3. Probe each supposed win

Pack the clear wins into few researchers, within your Fuel rows. None probes a
win it researched. Each tries to prove its wins wrong:

- Why is it like this today, and is the cause true?
- Does the fix work when tried? What could make it a loss?
- Is the number right, net of costs?

| Step | Verdicts |
|---|---|
| 4 close | no work; probe: loss; the user declined it in step 6 |
| 5 build | probe: confirmed, maybe with another fix, and Clear win holds |
| 6 ask | decision, from research or the probe; probe: confirmed, but Clear win does not hold; probe: unproven, recommend a cheap test first |

A step 5 win is a settled decision. One too big for the PR, or confirmed after
step 5's spawn, becomes a roadmap item. So does a change the user approves in
step 6.

Name each item `<name>-<yyyy-mm-dd>`. It has no issue and no `finalize`: its
prompt holds the task. Ask nothing about it. Note `waits <item>: <run:seq> ...`.

## 4. Close

A judgement call is enough: a serious gap comes back by itself.

- `state gap fixed <run:seq> --pr <url>`: only a PR that is open, or merged
  after the gap was logged.
- Else `state gap wontfix <run:seq> "<a short true reason>"`.

## 5. Build the clear wins

Pick `prompt`, then `spawn` in the background: one child engineer, one PR. Its
brief, and each roadmap prompt, lists the fixes under `## Gaps (private)`. Each
line is `<run:seq>: <fix>`, or `saving: <fix>` with no gap. Each fix has a
red-first test or a probe that shows the gap is gone. Go on to step 6 while it
builds. Your report says what was built.

### Clear win

A fix is a clear win only if all of these hold:

- A probe confirmed it on current `origin/main`.
- It is deterministic, has no trade-off and lowers no quality.
- It adds no new special state, flag, rule or judgment call.
- `state` gains no needless command, and its output carries the context to act.
- It saves tokens or round trips, or adds reliability.
- It takes the form `.claude/rules/agents-logic-ladder.md` picks.
- The kernel stays vendor-free.

## 6. Ask about the rest

1. Show one table, largest saving first: change, saving, cost.
2. Ask the decisions in that order, one at a time. Recheck each number first.
3. Put the small fixes with no trade-off into one question that takes several
   letters.

A cheap test is blind, such as replaying old cases against known results that
the tester never sees. On a yes, a researcher runs it. Its result is a new
verdict for step 3's table.

## 7. After the PR

The child marks its gaps `fixed` once its PR is open. Note each saving it
claims: `saving <pr url>: <claim>`.

## Privacy, every host

The store mixes gaps from every repo this machine ran. Commits, PRs, issues
and comments restate each friction in generic words: no gap text, run id or
other repo's name. Gap refs live only in notes and under `## Gaps (private)`.
Put this section in every brief you write.

## macOS

`uname -s` prints `Darwin`: post nothing public unapproved, before step 6 too.
Before `gh pr create`, each push and `gh pr ready`, the child asks you, with
the text it makes public. Show the user that text in a `Confirm` ask and rule
with their answer. Put this rule in the child's brief.
