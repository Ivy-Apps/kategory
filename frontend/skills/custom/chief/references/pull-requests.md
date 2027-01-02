# Pull requests

Read this for an approval `with words` or with an edit first, a merge that fails
or a blocked PR. Read it too for a refused archive, a red main, or to find whom a
merge affects.

Contents: The rows, Merge, No approver, After a merge, Archive, Main is red.

## The rows

"Owner" is the table in `SKILL.md`, Reaching an owner. The item prints the act.
This is what it does not say:

| Item | Do |
|---|---|
| `approved` | Merge |
| `blocked` | approved, but GitHub refuses the merge. Behind main: owner, bring main in. A rule: show the user the link, then `chief seen <handle>` |
| `nobody is set to approve PRs` | `/etc/kategory/approver` is there but names no usable GitHub login: nothing can merge. Only the user sets it |
| `ready for review`, and no `/etc/kategory/approver` | show the user. Their word is the approval: No approver, below |

- A PR that waits for its checks, a draft, a closed or `held` one and an epic's
  child PR give no item. A check with no result an hour after it started does.
  An epic's child PRs are its 10x lead's to merge.
- `red`, `conflicting`, `changes_requested` and `commented` show even while the
  agent works on it. `chief tell --item` hides one for at least 15 minutes, and
  for up to 6 hours while the agent works. New words or a new head make a new
  item.
- With an approver file: `red`, `conflicting`, `check_missing` or `blocked: behind
  main` on a PR the user approved: the brief or message says it is approved, and
  that chief merges a small fix with no new approval. Only `blocked` tells you it
  is approved. For the others run `gh pr view <url> --json latestReviews`.
- The user wants a small edit first: do not merge that head. Start a round
  (`launch.md`). Refused, since a run holds the PR: reach the run the refusal
  names. After the push, with an approver file: Merge, step 4, with `--judged`.
  With none: ask for their word on the new head.

## Merge

```bash
chief merge <url>
```

```bash
chief merge <url> --judged <full head sha> "<why it may land, one line>"
```

1. Never merge a PR you just started a round on. Wait until
   that round hands the PR over.
2. The detail says `with words`: read the approver's words before you merge,
   with `gh pr view <url> --json reviews,comments`, and the inline ones with
   `gh api --paginate repos/<owner>/<name>/pulls/<n>/comments`. They may ask for
   a change first. Then it is news for the owner.
3. Run `chief merge <url>`. Exit 0 merged it. Exit 1 by its text:
   - `it is not merged`: run it once more, then show the user.
   - `has not computed yet`: normal just after a merge. Act on the other rows,
     then run it again. After 3 tries, show the user.
   - Anything else is an outage: run it again.
4. Exit 2 with a `.patch` file: the head changed since the approval. Read the
   patch, or spawn a researcher when it is large. Judge it against the user's
   intent:

   | The change is | Do |
   |---|---|
   | a small bug fix, a clear win or a CI fix | merge with `--judged` |
   | very big, a changed design, a new risk, off the user's intent, malicious, or you are unsure | ask the user, with the link. On their yes, merge with `--judged` |

   A fix that makes a failing check pass is small, even in a workflow file. But
   to weaken or skip a check is a new risk, even when it makes a check pass. So
   is any change to auth, secrets, permissions or a policy.

   After the user's yes, their GitHub approval still stands. Ask for no second
   one, unless GitHub does.

   `--judged` takes the full sha. A new push voids it: read again.
5. Any other exit 2: do what it says, never `gh pr merge`. At `fix: chief watch`
   wait for the running one.

## No approver

With no file at `/etc/kategory/approver`, no PR ever reads `approved`. That is
so where the agents use the user's own GitHub account, which cannot approve its
own PR. `chief merge` then takes a PR that is ready for review, and GitHub's own
rules decide.

- Merge only on the user's word for that PR at that head, such as "merge 12". A
  new head needs their word again. The kernel cannot check that word. In
  autonomous mode, `autonomous.md` says when.
- When you show the PR, `state note` its link and the item's `head:`. Their word
  covers that head.
- No item tells you of the user's comments here. Read the reviews and comments
  before you merge: Merge, step 2.
- The kernel does not check here that no agent is at work on the PR. Look at the
  `agent` rows of `chief open` first. One is at work on it: wait.
  The lead that handed it over and is idle does not count.
- Hold the merge to the head you noted, which also logs their word:
  `chief merge <url> --judged <that full sha> '<their word>'`. Exit 2 names
  another head: show the user what changed, and ask again.
- A file that is blank or names no single login still refuses every merge.

## After a merge

`SKILL.md`, Everyday acts, holds the two texts. Besides that:

- The item of a 10x stays until it logs the merge.
- Any other owner that goes on: tell it, and let it finish.
- Affected are the `agent` rows of that repository in `chief open`, busy or idle,
  whose step is not `finished` or `stopped`. Leave out one that is idle with a
  clean PR. Look each time, also when an archive was refused.
- A `10x-engineer` row with `\N` as its repo may work there too: the summary query
  of `state.md` names its repositories.

## Archive

`chief archive <run>` ends an idle session and unlocks its worktree. It deletes
nothing, and the user can resume the session while Claude Code keeps it.

| Flow | Archive when |
|---|---|
| engineer | its PR merged: its run finished at ready |
| 10x-engineer | its run finished. Until then let it work |
| architect | its last PR merged and it asks nothing. It never had a PR: ask the user |
| any, stopped before it was done | at once. Ask nobody first, unless its PR is open |

A PR it marked ready for review is open: archive only when its run is over and
the user asks. The PR stays in `chief open`, and `chief merge` still takes it.
Red or conflicting later: a finished run's PR gets a round (`launch.md`). A stopped
run's: show the user, and start a round on their word. Any other open PR refuses.

Archive by default. Keep one only for a good reason, such as the user still
writing in it. A refusal says what is open: settle that, or show the user. Kept
or shown: `chief seen <handle>`. Never drop work for it.

An agent that still works: let it finish. When it may be stopped, and how:
`agents.md`, Stopping an agent. Only the user reopens a stopped run.

## Main is red

A red main holds no merge. The first that fits, then `chief seen <handle>`, but
not after a tell:

- An approved PR fixes it: merge it, launch nobody.
- A 10x already works in that repo: tell it. It has its own step for this.
- Else launch one new `engineer` on a new branch, never a round. Its brief holds
  the failed check and the PRs merged last. Tell the user.
