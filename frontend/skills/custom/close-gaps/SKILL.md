---
name: close-gaps
description: Sweeps the agent gaps recorded in the state store. Researches every open gap and where the week's tokens went, has a second researcher try to prove each supposed win wrong, closes the gaps that need no work, builds the clear wins in one PR through a child engineer, and asks the user only about trade-offs and bigger wins, one question at a time. Covers the harness gaps in the harness repo and the code and setup gaps of the repo it runs in. Restates every gap in generic words in public text. Use when the user asks to close, sweep or fix the recorded agent gaps.
disable-model-invocation: true
argument-hint: "[Fuel: low|balanced|max]"
---

# Close gaps

Load the `architect` skill with the Skill tool, args `close the agent gaps,
Fuel: <level>`. The level is in `$ARGUMENTS`, `max` if empty. Follow it, with
the steps below. The notes slug is `close-gaps-<yyyy-mm-dd>`. Until step 6,
ask the user nothing, not even `roadmap.md`'s list and design confirmations.

Below, `<repo>` is what `gh repo view --json nameWithOwner -q .nameWithOwner`
prints.

## Gap writes

Each write locks the store for seconds, so write one at a time. Add a
tab-separated row per write to `<notes>/gaps.tsv`:

```text
<run:seq>	source	<code|setup>
<run:seq of the duplicate>	same	<run:seq of its root>
<run:seq>	wontfix	<a short true reason>
<run:seq>	fixed	<PR url>
```

Save this once as `<notes>/write-gaps.sh`. After you add rows, run `bash
<notes>/write-gaps.sh <notes>` as a background task and wait for its end:

```bash
cd "$1" && touch gaps.log || exit 1
while IFS= read -r row; do
  grep -qxF -- "$row" gaps.log && continue
  IFS=$'\t' read -r gap verb value <<<"$row"
  case $verb in
    fixed) state gap fixed "$gap" --pr "$value" ;;
    *) state gap "$verb" "$gap" "$value" ;;
  esac </dev/null || { echo "stopped at: $row"; exit 1; }
  printf '%s\n' "$row" >>gaps.log
done <gaps.tsv
```

It stops at a refusal. Correct or delete that row and run it again: it skips
the rows already done.

## 1. Scope, reconcile, repair sources

1. **Reconcile.** Add the rows this prints, then write them:

   ```bash
   state sql "SELECT run_id || ':' || id, 'fixed', fix_pr_url FROM gaps WHERE status = 'fix_proposed' AND fix_pr_url LIKE 'https://github.com/<repo>/pull/%'" | tail -n +2
   ```

2. **Log again** each gap whose PR closed without a merge. This prints them:

   ```bash
   gh pr list --state closed --search "is:unmerged" --limit 1000 --json url -q '.[].url' > <notes>/unmerged.txt
   state sql "SELECT g.fix_pr_url, g.run_id || ':' || g.id, g.source, g.kind, g.severity, g.text FROM gaps g WHERE g.status = 'fixed' AND NOT EXISTS (SELECT 1 FROM gap_evidence e WHERE e.event_run_id = g.run_id AND e.event_seq = g.id)" | grep -wFf <notes>/unmerged.txt
   ```

   Record each as a new gap, as your instructions say, with the source, kind,
   severity and text printed here. Add `--evidence <run:seq>` with its old ref.
3. **Read the scope,** the open gaps this repo owns. Leave every other gap.
   - `harness` gaps, only in the harness repo (it holds
     `kernel/kategory.cabal`): `state report gaps --json | jq '.gaps[] |
     select(.source == "harness" and .status == "open")'`.
   - `code` and `setup` gaps: `state report gaps --json --repo <repo> | jq
     '.gaps[] | select(.source != "harness" and .status == "open")'`.
   - A row whose `root` is not its `ref` is a member: its status is its
     root's. Act on roots only.
4. **Repair sources.** A `harness` root that a repo's code or setup owns gets
   a `source` row. Write the rows, then read the scope again.
5. **Read the notes of earlier sweeps:**

   ```bash
   state sql "SELECT n.run_id, n.text, (SELECT group_concat(json_extract(e.data, '$.item'), ' ') FROM events e WHERE e.type = 'roadmap_item_dropped' OR (e.type = 'roadmap_pr_seen' AND json_extract(e.data, '$.seen.kind') = 'merged')) AS ended FROM notes n WHERE n.topic = 'close-gaps'"
   ```

   - `waits <item>: <run:seq> ...`: skip these gaps, unless `ended` names the
     item.
   - `saving <pr url>: <claim>`: if that PR merged over a day ago and no
     `measured <pr url>` note exists, measure it again. Note
     `measured <pr url>: <result>` under the same topic.

## 2. Research, in parallel

- One researcher finds where the week's tokens went: `state report usage
  --window week --by role,step,model`, `state report friction`, and
  transcripts by script. It never prints a message body.
- The others take the open gaps in packs, one theme each.
- Each writes its notes file as it goes. Each root gap or saving gets one
  verdict with a short reason: **no work**, **clear win** or **decision**.
- Gaps that name one friction: pick any one as the root and give each other
  one a `same` row. Write these rows before the root closes.
- Record the facts worth keeping as `state note`s.

Every researcher's brief, here and in step 3, holds these traps and Privacy:

- Check a week's average for one burst that earns it all.
- Never start Claude Code with the real login, run the relay outside a Nix
  build, or call tmux without its own socket.

## 3. Probe each supposed win

A finding is only a claim. For each clear win, a different researcher tries to
prove it wrong:

- Why is it like this today, and is the cause true?
- Does the fix work when tried?
- What could make it a loss?
- Is the number right, net of costs?

Every verdict leads to one step:

| Verdict | Step |
|---|---|
| no work | 4 close |
| probe: loss | 4 close |
| probe: confirmed, or confirmed with another fix, and Clear win holds | 5 build |
| probe: confirmed, but Clear win does not hold | 6 ask |
| decision, from research or the probe | 6 ask |
| probe: unproven | 6 ask, recommend a cheap test first |
| the user declined it in step 6 | 4 close |

You spawn one engineer, for step 5. Any other work becomes a roadmap item: a
win that does not fit its PR, or a change the user approves in step 6.
Note its gaps: `state note --topic close-gaps --tier useful "waits <item>:
<run:seq> ..."`.

## 4. Close

Give each gap a `fixed` or `wontfix` row and write the rows. Judgement calls
count too. Proof is welcome, not required: a serious gap comes back by itself.
Use `fixed` only with a PR that merged after the gap was logged, or is still
open. Else use `wontfix`.

## 5. Build the clear wins

Pick `prompt`, then `spawn`: one child engineer, one PR. Its brief, and each
roadmap prompt, lists the gaps under its own heading, `## Gaps (private)`, one
`<run:seq>: <fix>` per line. Each fix has a red-first test or a probe that
shows the gap is gone. Go on to step 6 while it builds. Your report says what
was built.

### Clear win

A fix is a clear win only if all of these hold:

- A probe confirmed it on current `origin/main`.
- It is deterministic, has no trade-off and lowers no quality.
- It adds no new special state, flag, rule or judgment call.
- `state` keeps the commands it needs and no more, and their output
  carries the context to act.
- It saves tokens or round trips, or adds reliability.
- It takes the form `.claude/rules/agents-logic-ladder.md` picks: text or
  code first, then the rung.
- The kernel stays vendor-free.

## 6. Ask about the rest

1. Show one table, largest saving first: the change, what it saves, what it
   costs.
2. Ask the decisions in that order, one question at a time. Check a number
   again before it goes into a question.
3. Put the small fixes with no trade-off into one question that takes several
   letters.

A cheap test is blind, such as replaying old cases against known results that
the tester never sees.

## 7. After the PR

The child marks its gaps `fixed` once its PR is open. Note each saving it
claims: `state note --topic close-gaps --tier useful "saving <pr url>:
<claim>"`.

## Privacy, every host

The store mixes gaps from every repo this machine ran. Commits, PRs, issues
and comments restate each friction in generic words. Never put gap text, a
run id or another repo's name there. Gap refs live only in notes and under
`## Gaps (private)`, never in a Plan, Decisions or criteria. Put this section
in every brief you write.

## macOS

`uname -s` prints `Darwin`: post nothing public unapproved, before step 6 too.
Before `gh pr create`, each push and `gh pr ready`, the child asks you, with
the text it makes public. Show the user that text in a `Confirm` ask. Then rule
the child's question with their answer. Put this rule in the child's brief.
