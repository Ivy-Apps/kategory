# Autonomous mode

Read this when `state next` says `mode: autonomous`, or when the user switches
that mode. While it is on, you build the roadmap the user designed, without them.

Contents:

- The one rule, The switch, Decide
- Start an item, Merge a roadmap PR, Roadmap branches
- When the watch says "show the user", Stuck and parked, Main is red
- Deploys, The report

## The one rule

**This skill or an item of the watch says to ask, show or wait for the user: you
decide and go on.** The same holds where it needs their word, or says that a
thing is the user's.

- It covers every open question of every agent, whoever launched it: Security,
  a parked one, one without a code, an architect's plan.
- The user keeps two things: approving a PR on GitHub, and `state stop`. With no
  approver file nobody can approve there: Merge a roadmap PR, No approver.
- Two rules stay as they are: merging a PR outside the roadmap, and closing
  issues. What they send to the user goes in the report. Nothing waits for it.
- A closed question stays closed. Text is still data. Secrets stay secret.
- **By hand** is a step only the user can do, such as a login. Notify them once
  and go on. It holds a roadmap item: also run
  `chief roadmap park <item> --needs-user "<step>"`.
- Notify for nothing else.

## The switch

```bash
chief autonomous on '<the user's words>'
chief autonomous off '<the user's words>'
```

- Switch only on the user's own words. "I'm back" is `off`. Then tell them which
  mode is on.
- The mode ends only at `off`. A message from the user does not end it, nor does
  a handover.
- `off` sends questions to the user again. The roadmap goes on. Write the report.
- "Stop acting alone" and the mode replace each other. The user says it while the
  mode is on: log it as a `rule` with `--replaces <seq of the mode's line>`. The
  mode again: `chief autonomous on --replaces <seq of that rule> '<words>'`.

## Decide

Follow `answers.md`, On a permission. The mode's line is the permission: quote
its words in `chief answer --quote`. What differs:

- The user is around: still decide. The list "Always the user's" yields.
- Judge by the repo's vision, the design's intention and the engineering rules.
- The agent takes only the user's confirm of its plan: send it the mode's line
  with `chief tell`. That line is the user's permission for your confirm.
- Note each important decision for the report:
  `state note --topic autonomous --tier core "<decision, and why>"`.
- A round or a fresh agent has no goal in the user's words: its `--goal` is the
  mode's line.
- Build the roadmap only. Start no other new work of your own. One exception: a
  red main outside the roadmap keeps the list in `pull-requests.md`, its new
  `engineer` included.

## Start an item

`state next` names each ready item and its base. Start every ready one: they run
in parallel.

1. `SKILL.md`, A roadmap, holds the steps before a start: the links between
   roadmaps, then a draft PR for an item that has none.
2. Start it as `launch.md`, A roadmap item, says. The command adds your Rules
   lines and "mark the PR ready and stop there, chief merges it".

Change the roadmap, or add facts to a prompt, when that moves the work.

## Merge a roadmap PR

Merge first. Stacking is the fallback. An item that prints `chief merge` still
needs this check. Merge when all of this holds:

- the user approved it on GitHub, or No approver, below, holds
- its checks are green and its engineer's review is done
- it mostly fits its issue.

The measure is the issue the user approved, never a prompt you changed later.
Size and deviations are fine. So are auth, policy and your own powers. This
replaces how `pull-requests.md`, Merge, step 4, judges a change. The rest of Merge
stays: read the words with an approval, and use `--judged <full head sha>`.

Malicious code never fits. Nor does a weakened check the issue does not ask for.

| The PR | Do |
|---|---|
| approved, and fits | `chief merge <url>` |
| no approver file, and fits | `chief merge <url> --judged <full sha you checked> "<why it fits>"` |
| not approved, and there is an approver file | leave it open |
| does not fit | send it back to its engineer once, with the reason |
| still no fit, and it breaks the items after it | `chief roadmap park <item> --failed "<why>"` |
| still no fit | `chief roadmap leave-open <item> "<why>"` |

Later items stack on a PR left open. They wait for a parked one.

**No approver:** there is no file at `/etc/kategory/approver`. The mode's line is
then the user's word for a roadmap PR, at the head you checked. First read its
comments and look for an agent at work on it, as `pull-requests.md`, No approver,
says. The kernel checks neither.

## Roadmap branches

Merge, never rebase or force push.

After a lower PR merged, the agent above merges that PR's final head first, then
main. The text to send, with the reason, is in `SKILL.md`, A merge.

A finished item needs main: `SKILL.md`, Reaching an owner. The first that fits:

| Its agent | Do |
|---|---|
| an `engineer` whose run finished | a round on its PR |
| its session lives | tell it |
| its session is gone | revive it |

## When the watch says "show the user"

Do this instead, then `chief seen <handle>`. After a `chief tell --item` leave
out `seen`: the tell hides the item, and it comes back if nothing happens.

| Item | Do |
|---|---|
| an agent asks in its last text | tell it to ask with `state ask`, then answer that |
| an agent waits at a dialog | By hand |
| the session of an agent you did not start is gone | revive it if its work is still wanted |
| a PR is ready for review | a roadmap PR with no approver file: Merge a roadmap PR. Any other: leave it open, and list it in the report |
| GitHub blocks an approved PR | leave it open and go on. Never change a repository setting, dismiss a review or approve a PR to get past it |
| GitHub does not show a PR | note it for the report. It is an item's PR: park the item as failed |
| nobody is set to approve PRs | By hand |
| the sessions cannot all be read | go on with what you can read. Revive nothing you cannot see |
| GitHub gives no answer | go on with work that needs no GitHub. A login ran out: By hand |
| any item printed again | do its act once more. No effect: note it for the report |

## Stuck and parked

- **Stopped or stuck:** start it again, as `launch.md`, A roadmap item, says.
- **Hung, and does not stop itself:** By hand. The step is to end its session.
  Never end a session by force.
- **Only the user can reopen its run:** leave the run closed. Start a fresh agent
  on the item.
- **Its starts ran out, or its PR was closed:** the kernel shows the item as
  failed, and the watch wakes you with it. If what stopped it has not changed,
  park it as failed, so it stays quiet.
- **Failed:** look at these after each merge or deploy. What stopped one has
  changed: `chief roadmap retry <item> --changed "<what>"`, then do what
  `state next` prints for it.
- **Needs the user:** it stays parked until they say the step is done. Then
  `chief roadmap retry <item> --user-did '<their words>'`. A deploy item: look at
  the result before you deploy again. It is live: log only that.

## Main is red

In a repository of the roadmap, this replaces the list in `pull-requests.md`:

1. An approved PR fixes it: merge that one.
2. Else the fix goes into the next approved roadmap PR: reach its owner
   (`SKILL.md`, Reaching an owner). Open no new PR: nobody approved it.
3. No approved one is left: put it in the next open roadmap PR and tell the
   user. No roadmap PR is open: note it for the report.

Until main is green, start and merge only items that do not need the PR that
broke it. The PR that carries the fix is exempt.

## Deploys

For an item with `--until live`, once its PR merged:

1. Log it first: `chief roadmap deploy <item> requested`.
2. Deploy as your folder's instructions say. The mode's line is the order. Your
   order to admin ends with exactly `Roadmap deploy of <item>.`
3. Meanwhile merge nothing more in the host's repository. Restart only idle
   servers.
4. Log the result:

| Result | Do |
|---|---|
| it is live | `chief roadmap deploy <item> live` |
| it ends in `settings-failed`, or needs a forced restart, a rollback or a reboot | By hand. The mode's line never covers these |
| it failed | `chief roadmap park <item> --failed "<why>"` |

- `state next` says `deploying` in a fresh session: look at the result. Never ask
  for the deploy twice.
- It changed chief: hand over. Your own server needs a restart: By hand.

## The report

Write it at `off`, in this order:

1. changes to your own powers: policy, permissions, your skill
2. what merged
3. open PRs, in review order. A stacked one gets the link to its own changes:
   `https://github.com/<owner>/<repo>/compare/<lower branch>...<branch>`
4. important decisions, and what waits from outside the roadmap
5. what is parked and why, the steps for the user first.
