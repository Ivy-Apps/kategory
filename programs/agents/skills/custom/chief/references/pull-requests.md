# Pull requests

Contents: The rows, Merge, After a merge, Archive, Main is red.

## The rows

"Owner" is the table in `SKILL.md`, Reaching an owner. A PR's item names its
state, its detail, its run and its session. The first column is that state, or
what the item's first line says.

| Item | Do |
|---|---|
| `ready` | tell the user it waits for review, with the full link, unless the agent's last text, already at hand, did. Then `chief seen <handle>` |
| `approved` | Merge |
| `changes_requested`, `commented` | owner: the user wrote on the PR, answer it there |
| `red` | owner: the failed checks the detail names. Fix them |
| `conflicting` | owner: the PR conflicts with main. Then the Both sides line |
| `checks_running`, `check_missing` | owner: the check with no result |
| `blocked` | approved, but GitHub refuses the merge. Behind main: owner, bring main in. A rule: show the user the link, then `chief seen <handle>` |
| the main branch is red | Main is red |
| `merged` | After a merge |
| an agent is done | Archive |
| an agent stopped before it was done | Archive, without asking. The item says to show the user: do that |

- A PR that waits for its checks, a draft, a closed or `held` one and an epic's
  child PR give no item. A check with no result an hour after it started does. An epic's child PRs are its 10x lead's to merge.
- `red`, `conflicting`, `changes_requested` and `commented` show even while the
  agent works on it. `chief tell --item` hides one until the agent rests, for 6
  hours at most. New words or a new head make a new item.
- `red`, `conflicting`, `check_missing` or `blocked: behind main` on a PR the
  user approved: the brief or message says it is approved, and that chief merges
  a small fix with no new approval. Only `blocked` tells you it is approved. For
  the others run `gh pr view <url> --json latestReviews`.

## Merge

```bash
chief merge <url>
```

```bash
chief merge <url> --judged <full head sha> "<why it may land, one line>"
```

1. Never merge a PR you just started a round on. Wait until that run is over.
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

## After a merge

1. The owner is a 10x that goes on: `<url> is merged. Run your merge loop. Then
   state next.` Its row stays until it logs the merge.
2. Any other owner that goes on: tell it, and let it finish.
3. The owner is finished: Archive.
4. Tell each agent at work in that repo, once per batch of merges:
   `<urls> merged to main. Bring main in when it suits you, by rebase or merge,
   as you see fit. Your step does not change. Then state next.` Leave out agents
   that are idle with a clean PR.
   They are the `agent` rows of that repo in `chief open`, busy or idle, whose
   step is not `finished` or `stopped`. Look each time, also when an archive was
   refused. Reach each as `SKILL.md`, Reaching an owner, says.
   A `10x-engineer` row with `\N` as its repo may work there too. This lists the
   repos of its child runs:

   ```bash
   state sql "SELECT DISTINCT json_extract(data, '$.repo') FROM events WHERE json_extract(data, '$.repo') IS NOT NULL AND run_id IN (SELECT id FROM runs WHERE parent_run_id = '<run>')"
   ```

## Archive

`chief archive <run>` ends an idle session and unlocks its worktree. It deletes
nothing, and the user can resume the session while Claude Code keeps it.

| Flow | Archive when |
|---|---|
| engineer | its PR merged: its run finished at ready |
| 10x-engineer | its run finished. Until then let it work |
| architect | its last PR merged and it asks nothing. It never had a PR: ask the user |
| any, stopped before it was done | at once. Ask nobody first |

Archive by default. Keep one only for a good reason, such as the user still
writing in it. A refusal says what is open: settle that, or show the user. Kept
or shown: `chief seen <handle>`. Never drop work for it.

- **A stopped run**: tell the user what you closed and why it had stopped. Add
  the way back that the command prints. Only the user reopens the run.
- **An agent that still works**: let it finish. Stop it only when the user's
  words cancel or move the work, or another agent has it. Then send the message
  the refusal prints, so that the agent stops itself. Once it stopped, archive
  it and tell the user.

## Main is red

A red main holds no merge. The first that fits, then `chief seen <handle>`, but
not after a tell:

- An approved PR fixes it: merge it, launch nobody.
- A 10x already works in that repo: tell it. It has its own step for this.
- Else launch one new `engineer` on a new branch, never a round. Its brief holds
  the failed check and the PRs merged last. Tell the user.
