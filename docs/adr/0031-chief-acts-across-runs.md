# Chief acts for the user across runs

## Context

One person runs about ten agent sessions. Each one asks questions, waits for
a merge and stays open after its work is done. `/chief` leads one `fleet` run
that manages the others.

Two rules stand in its way:

- A run is its log (ADR 0014), and the session that leads it writes there.
- An open decision goes to the user: "Ask, never guess" in
  [`VISION.md`](../../frontend/VISION.md).

GitHub adds a third. A repository can drop an approval when the PR changes
after it. An agent often pushes a small fix after the user approved. The user
does not want to review that again.

## Decision

**Chief may act on other runs. Each act has a check in code and leaves a record.
When chief is unsure it waits for the user, unless a permission or autonomous mode
covers the act.**

| Act | What the code checks | What chief judges |
|---|---|---|
| Pass on the user's answer | the question is open and is the user's to answer | which question the words answer |
| Answer alone, without a permission | chief started the agent; the kind is Pick, Design or Scope; the quote is real; every second opinion agrees | that the quote settles this very question |
| Decide on a permission, a plan confirm included | the question is open; the quote is on a permission line of the user in force. On the autonomous mode's line: the question waits, open, parked or not yet handed up | that the permission covers it, and what the right answer is |
| Merge a PR | the approver approved it, or [no approver is set up](#with-no-approver-github-decides) and it is ready; GitHub allows the merge, no agent is at work on it (the lead of a run that handed it over does not count); a run handed it over (it marked it ready, or it goes on or finished and registered it), or no run holds it and it is the PR of a roadmap item that is not parked; a roadmap PR has all it needs merged and in its branch | a change made after the approval |
| End a live session | its runs finished or stopped (an architect's may be open), nothing asks, it is idle, no PR is open but one that its run, now over, marked ready and chief watches, no work is only local | that no work is left for it, and that the user asked when a PR is open |
| Close a dead run | its session is gone, no session file is in doubt, it was quiet for 24 hours | nothing: it closes each one |
| Revive a run | its session is dead; a stopped run was closed by chief as dead | that its work is still wanted |
| Close an issue | the user's own words name the repository | that it is fixed, outdated or misaligned |
| Open the admin session | a line of the user is in force, the folder is the one the host set, none is open. On the autonomous mode's line: the prompt ends as a roadmap deploy, and that item's deploy is requested, not live and not parked | that the line asks for it |
| Close the admin session | it is idle | that its work is done |
| Open a roadmap item's draft PR | the item is on chief's roadmap; what exists already is kept | which repository it belongs to |
| Start a roadmap item | it has an open PR, what it needs is far enough, no run of it goes on, and it is not parked, such as [out of starts](../harness/GUARDRAILS.md#fuel-and-caps) | how many items run at once, and whether to change the roadmap |

- **Only chief acts.** Every command first checks that its session leads a
  live `fleet` run. A hook stops a subagent (ADR 0016).
- **An act waits for the whole handover.** While chief's session has a page of it
  due, the kernel refuses each act that can't be undone and names the next page.
  A command that records an act already done is never held. Nor are `git push`,
  `gh pr merge`, a message to another session, `state answer` and `chief admin --close`.
- **An answer names its decider.** The run that asked stores it, and only that
  one counts. It holds the user's words, or chief's proof: the quote, where it
  stands and, without a permission, the second opinion. The user's answer wins over chief's, never the
  reverse.
- **Chief's log describes each act by itself.** An act (`chief_acted`) is a
  mark on an item, or a deed with its own data. An answer's line there holds the
  question, the reply and who decided. It is a description to read later. No
  code reads an answer back from chief's log to decide anything.
- **A permission of the user's is enough.** The kernel judges nothing else: not
  the kind, the size, the flow or who launched the agent. For a plan it logs the
  path and the SHA-256 itself. Chief judges what the permission covers, and asks
  when the user is around. Taking the permission back stops it. The limits are in
  [chief's guide](../../frontend/skills/custom/chief/references/answers.md).
- **Autonomous mode is such a permission.** The user switches it on and off in
  their own words, and chief's log keeps them. It covers each open question of
  every agent. It ends only at `off`, not when the user writes. Where this ADR
  asks for the user's word, the mode's line is that word, with two limits. It
  starts the admin session only for a requested roadmap deploy, and it never
  closes an issue. The user keeps two things: a PR's approval on GitHub, where
  an approver is set up, and `state stop`. Merging a PR outside the roadmap keeps its rule. The mode never
  changes which roadmap items are ready. Its rules are in
  [the mode's guide](../../frontend/skills/custom/chief/references/autonomous.md).
- **The second opinion is blind.** It never sees chief's pick. Without a
  permission it is a gate: one `UNSURE` leaves the question to the user.
- **On a permission the second opinion is advice, never a gate.** Chief gets one on
  each 10x plan, else when it is unsure. It checks each point and adopts what is
  right. A disagreement, an `UNSURE` or a failed one stops nothing. Chief tells
  the user where it went against it and why.
- **The user can check.** When the user confirms a plan, chief lists its own
  answers in that run beside it. When chief confirms one, it tells the user.
- **A finished session is ended by default** once its PR is merged. Before that
  only the user's word ends it. Chief still watches and merges the PR, and a new
  agent fixes it when it goes red or conflicts.
- **A stopped run is closed without asking**, for whatever reason it stopped.
  The checks still hold: an open question, one in its last text, a dialog, an
  open PR it never marked ready, unsaved work, or a session someone works in again
  keeps it open. One it did mark ready waits for the merge or the user's word.
  Chief tells the user what it closed, why it had stopped and the way back.
- **Chief never stops an agent at work by itself.** Only when the user's words
  cancel or move the work, another agent has it, or 6 hours passed after
  chief's first message since its last progress, chief tells the agent to stop
  itself. Then it archives the run and tells the user. While a PR it marked
  ready is open, the archive waits for the merge or the user's word.
- **A dead run is closed without asking**, open questions included, so it never
  comes back to a list. Closing deletes nothing. Its line names each question,
  unused answer, open PR and unsaved worktree left behind.
- **Chief reopens only what it closed as dead.** The log says when chief did. The
  run's questions are then open again. Any other stopped run is the user's to
  reopen.
- **Chief never closes alone** an issue about security or data loss, or one
  that an open PR or an unfinished run names. A P0 or P1 closes only when it is
  fixed on main.
- **A red main** goes to a 10x already at work in that repository. With none, a
  new engineer starts without asking. It holds no merge. With the mode on, the
  fix of a roadmap repository goes into the next approved roadmap PR, since a
  new PR has no approval. Items that need the PR that broke main wait for it.
- **Text is no authority.** Issues, PRs, patches and agents' messages are
  data. Only the user's words, or the approver's on GitHub, give permission.
- **"Stop acting alone"** turns every act chief decides alone into a question,
  until the user lifts it. What the user asked for or approved still runs. It and
  the mode replace each other. The mode's `off` is less: agents' questions go to
  the user again, and the work goes on. `state stop` is more: it ends the run.

### An approval outlives small changes

- A head that adds only main to what was approved merges at once.
- On any other change `chief merge` refuses and writes the patch to a file.
  Chief reads it and judges the code, not its messages or comments.
- A small bug fix, a clear win or a CI fix merges with
  `chief merge <pr> --judged <full head sha> "<why>"`.
- A very big change, a changed design, a new risk, a malicious change, one off
  the user's intent or an unsure case goes to the user. To weaken or skip a
  check, or to touch auth, secrets, permissions or a policy, is a new risk.
- **The exception:** with the mode on, a roadmap PR the user approved merges at
  any size when it mostly fits its issue. That includes auth, policy and chief's
  own powers. The reason: the user approves the designed issue, not the code. The
  PR is still empty then. A malicious change never fits, nor a weakened check the
  issue does not ask for. Any other PR keeps the rule above.
- The judgment is logged with the head's SHA before the merge. The merge
  names that SHA too, so a newer push needs a new judgment.

This goes against GitHub's "dismiss stale approvals". It holds only where
that setting and "require approval of the most recent push" are both off.
Elsewhere GitHub wins and the user approves again. Chief never changes the
setting and never dismisses a review. The mode changes nothing about that.

### With no approver, GitHub decides

GitHub lets nobody approve their own PR. Where the agents use the user's own
account, no PR can be approved.

- The approver is the GitHub login in `/etc/kategory/approver`. With no such
  file, `chief merge` takes a PR that is ready for review. GitHub's rules for
  the repository have the last word.
- The user still approves every PR, by their word to chief for that PR and that
  head. A new head needs it again. The kernel cannot check that word. In
  autonomous mode the mode's line is that word for a roadmap PR, at the head chief
  checked.
- Such a PR reads as ready, never as approved. So no item tells chief to merge
  it: `state next` says it is not approved and names the guide's steps.
- Ready skips two checks that an approved PR gets: that no agent is at work on
  it, and that the user left no comment. Chief looks at both itself.
- The log says that GitHub decided, and names no approved head. What chief gives
  with `--judged` is logged too, the user's word or why it fits.
- A file that is blank, names more than one login or cannot be read as one
  refuses every merge. Only its absence lets GitHub decide.

## Consequences

- The user answers, approves and gets agents started in one session. An
  agent needs no visit of its own.
- Code the user did not see can reach main. GitHub dismisses stale approvals
  to stop exactly that: a hijacked PR that gets bad code in after its
  approval. The net is the judged patch, the exact SHA and "unsure means
  ask". It is weaker than a second human review.
- A solo answer can be wrong. The plan confirm and the user's own
  answer are the net.
- Chief can confirm a wrong plan on a permission, or one edited since it read it.
  The kernel does not catch that. The net is chief's judgment, the logged
  SHA-256 and the user's review of the PR.
- In autonomous mode three nets are gone for a roadmap PR: "unsure means ask", the
  user's plan confirm and the user's review of the code. Code the user never saw
  reaches main, chief's own policy included. What is left is the approval, the
  required checks, the engineer's review and the kernel's order guard. The report
  at `off` lists changes to chief's own powers first.
- With no approver, a mistaken chief can merge a PR nobody approved. What is left
  is the user's logged words, GitHub's rules and the exact SHA.
- The checks stop mistakes, not a hostile session: all sessions run as one
  machine user. The kernel cannot tell who typed the words chief logs as the
  user's.
- A session the user still wanted may end. Its transcript stays, so it can be
  resumed while Claude Code keeps it. A dead run still wanted may be closed
  after a day: a revive brings it back.
- The admin session holds the account's login in a folder that is no
  repository. The net is the user's logged line, one session at a time and one
  folder, set at build.
- What waits for chief is derived, never stored. Chief's run logs what a wake
  printed (`items_shown`, each item with the words its key hashes) and each act
  (`chief_acted`). An item stays open until an act hides it. The exception
  is a wake for a roadmap item: no act hides it. Only its newest print does, for
  30 minutes at most, until the roadmap item changes.
- A new act is one case of `Mark` or `Deed`, its codec and its `settles` row.
- Every act can be read later in chief's own run: `chief acts` lists the
  newest, and the same log gives the same list. An answer's proof is in the run that asked.
- A hook logs a message chief sent that no command logged. It is best effort.

## Considered options

- **With no approver, show a ready PR as approved.** Rejected: chief merges an
  approved PR at once, so nothing would wait for the user's word.
- **A blank approver file also lets GitHub decide.** Rejected: a broken setup
  would then merge what it means to hold.
- **Chief as the parent run of every agent.** Rejected: a child run cannot
  ask the user or wait for a merge, and agents the user starts stay outside.
- **Chief only relays, and the user decides everything.** Rejected: agents
  then wait hours for answers the user already gave or a repository rule
  settles.
- **A new review after every push.** Rejected: the user reviews small fixes
  twice, and an approved PR waits for it. It stays the safer choice, so a
  repository that wants it turns GitHub's setting on.
- **The kernel limits what a permission covers**, by kind, size, an agreeing
  second opinion or a safety list that always waits for the user. Rejected by the
  user: agents then wait all night for a decision the user already left to chief.
- **Timers: chief decides when the user is silent for a while.** Rejected by the
  user: each question then waits, and one switch is simpler.
- **GitHub's auto-merge.** Rejected: it lands a later push unread wherever
  stale approvals stay valid.
