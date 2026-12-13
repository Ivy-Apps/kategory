---
name: close-gaps
description: Closes the agent gaps recorded in the state store with one incremental, net-positive PR. Reconciles the gaps already proposed, repairs defaulted sources, proposes duplicate links, researches each open gap on origin/main, triages them and the links with the user and builds only the clear wins, each with a red-first test or probe. Sweeps the harness gaps in the harness repo and the code and setup gaps of the repo it runs in. Restates every gap in generic words in public text. Use when the user asks to close, sweep or fix the recorded agent gaps.
disable-model-invocation: true
argument-hint: "[Fuel: low|balanced|max]"
---

# Close gaps

Load the `engineer` skill with the Skill tool and follow it, with this brief.
A typed `/close-gaps` starts no run, so loading `engineer` does.
`$ARGUMENTS` (may be empty) carries the Fuel.

## Brief

- **Goal:** one incremental, net-positive PR per run, in the repo you run
  in. Build only the clear wins (below). When a verdict is not obvious,
  triage it with the user.
- **Scope:** the gaps this repo owns. Leave every other gap open. The
  report lists every source, so filter on `source` yourself.
  - `harness` gaps, only in the harness repo (it holds
    `programs/agents/kernel/`): `state report gaps --json | jq '.gaps[] |
    select(.source == "harness")'`.
  - `code` and `setup` gaps of runs in this repo: `state report gaps --json
    --repo <owner/name> | jq '.gaps[] | select(.source != "harness")'`.
    `gh repo view --json nameWithOwner` names the repo.
  - A JSON row holds `ref`, `run`, `repo`, `kind`, `source`, `severity`,
    `status`, `root` and `text`. A row whose `root` is not its `ref` is a
    member: its status is its root's. Act on roots only.
- **Reconcile first:** for each root in scope with status `fix_proposed`,
  take its `fix_pr_url` from the table `state report gaps` prints. The JSON
  has no PR url. Then run `gh pr view <url> --json state`.
  - `MERGED`: `state gap fixed <run:seq> --pr <url>`.
  - `OPEN`: skip the gap; its PR may still fix it.
  - `CLOSED`: it counts as open again. Triage it with the rest: `state gap
    wontfix` and a new `state gap proposed` both accept a proposed gap.
- **Repair sources:** a gap logged before gaps carried a source reads as
  `harness`. List the ones never re-sourced:

  ```sh
  state sql "SELECT e.run_id || ':' || e.seq AS gap, json_extract(e.data, '$.text') AS text FROM events e WHERE e.type = 'gap' AND json_extract(e.data, '$.source') IS NULL AND NOT EXISTS (SELECT 1 FROM events s WHERE s.run_id = e.run_id AND s.type = 'gap_sourced' AND json_extract(s.data, '$.gap') = e.seq)"
  ```

  Judge each open one by its text. Run `state gap source <run:seq>
  <harness|code|setup>` for each that a repo's code or setup owns.
  Some older kernels stored a missing source as `harness`, so the query
  misses those. Judge the text of every open `harness` root too, and
  re-source one a repo owns the same way. Then read the scope again.
- **Propose duplicate links:** group the open gaps in scope that name one
  friction, across runs and repos. Propose to link each other one to the
  group's root. Link nothing yet: a link lands on another run's log and
  stays, so the user confirms it in triage. A dup must be exactly `open`. A
  root must not be `fixed` or `wont_fix`.
  - The root is the oldest: the earliest run `created_at` (`state sql
    "SELECT id, created_at FROM runs"`), then the lowest seq.
  - A gap whose fix PR closed unmerged counts as open, but its status stays
    `fix_proposed`, so it cannot be a dup. Make it the root of its group.
    Leave a second such gap unlinked.
  - `state void` acts only on the run here. A wrong link on one of this
    run's own gaps is undone with `state void <seq> "<why>"` on its
    `gap_same` line. A wrong link on another run's gap stays.
  - The first run after `state gap same` shipped proposes links for the
    whole backlog.
- **Research:** pack the proposed roots into the researchers your Researchers Fuel
  row allows. Each reports per gap: proven on `origin/main` or not, a fix
  sketch, its size, its risk and a clear-win verdict by the test below.
- **Triage:** the triage table is the plan: each root, its verdict, risk
  and complexity, with each proposed link `<dup> -> <root>` under its root.
  The `confirm` state asks it. After the user confirms, run `state gap same
  <dup> <root>` for each confirmed link. Then run `state gap wontfix
  <run:seq> "<reason>"` for each rejected root. The reason may name a
  tracking issue.
- **Build:** the clear wins in one PR. Each fix has a red-first test or a
  probe proving the gap is gone. After the final diff, before `gh pr
  ready`, run `state gap proposed <run:seq> --pr <url>` for each root it
  fixes. Its members follow it.
- **Privacy, every host:** the store mixes gaps from every repo this machine
  ran. Commits, PRs, issues and comments restate each friction in generic
  words. Never quote gap text. Never name a run id or a repo. Keep
  `<run:seq>` and gap text in the notes only: the plan, which becomes the
  PR body, names each fix in generic words. Put this Privacy line in every
  brief you write.
- **macOS** (`uname -s` prints `Darwin`): post nothing public unapproved.
  Before `gh pr create`, each push and `gh pr ready`, show the user the text
  it makes public in a `Confirm` ask.

## Clear win

A fix is a clear win only if all of these hold:

- The gap is proven on current `origin/main`.
- The fix is deterministic and low risk.
- It adds no new special state, flag, rule or judgment call.
- `state` keeps the commands it needs and no more, and their output
  carries the context to act.
- It saves tokens or round trips, or adds reliability.
- It uses the strongest rung of the logic ladder: pure code over impure
  code, over hooks, over prose.
- The kernel stays vendor-free.
