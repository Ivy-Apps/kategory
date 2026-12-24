# Pull requests

Contents: The rows, Merge, After a merge, Archive, Main is red.

## The rows

"Owner" is the table in `SKILL.md`, Reaching an owner. Each row names its run
and session.

| Row | Do |
|---|---|
| `ready` | tell the user it waits for review, with the full link, once per head. Skip it only when the agent's last text, already at hand, shows it told them |
| `approved` | Merge |
| `changes_requested`, `commented` | owner: the user wrote on the PR, answer it there |
| `red` | owner: the failed checks the detail names. Fix them |
| `conflicting` | owner: the PR conflicts with main. Then the Both sides line |
| `check_missing` | owner: the required check that never ran |
| `no_required_check` | tell the user once: the repo needs a required check before anything merges |
| `main_red` | Main is red |
| `held` | wait. The detail says who works on it or what cannot be read |
| `merged` | After a merge |
| `finished` | Archive |
| `stopped` | show the user. `chief archive` refuses it, and only the user reopens it |

- A PR with running checks, a draft, a closed one and an epic's child PR show no
  row. An epic's child PRs are its 10x lead's to merge.
- `red`, `conflicting`, `changes_requested` and `commented` show even while the
  agent works on it. Send the news once per head and detail: new words or
  another failed check on the same head are news.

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
3. Run `chief merge <url>`. Exit 0 merged it. Exit 1 is an outage: run it again.
4. Exit 2 with a `.patch` file: the head changed since the approval. Read the
   patch, or spawn a researcher when it is large. Judge it against the user's
   intent:

   | The change is | Do |
   |---|---|
   | small, a fix or an improvement | merge with `--judged` |
   | malicious, significant, off the user's intent, or you are unsure | ask the user, with the link |

   A change to auth, secrets, CI or a policy is significant. `--judged` takes
   the full sha, not the row's short one. A new push voids it: read again.
5. Any other exit 2 says why. Do what it says, never `gh pr merge`.

## After a merge

1. The owner is a 10x that goes on: `<url> is merged. Run your merge loop. Then
   state next.` Its row stays until it logs the merge.
2. Any other owner that goes on: tell it, and let it finish.
3. The owner is finished: Archive.
4. Tell each agent at work in that repo, once per batch of merges:
   `<urls> merged to main. Bring main in when it suits you, by rebase or merge,
   as you see fit. Your step does not change. Then state next.` Leave out agents
   that are idle with a clean PR.
   No row shows an agent at work, so look each time, also when an archive was
   refused. `state report runs` lists the `active` runs. This query gives their
   sessions and folders:

   ```bash
   state sql "SELECT run_id, session_id, json_extract(data, '$.launch_dir') AS folder, max(time) AS started FROM events WHERE type = 'session_started' GROUP BY run_id ORDER BY started DESC LIMIT 50"
   ```

   Take the active ones whose folder is in that repo, but not your own run. Then
   Reaching an owner, for a live session only: never revive one for this news.

## Archive

`chief archive <run>` ends an idle session and unlocks its worktree. It deletes
nothing, and the user can resume the session while Claude Code keeps it.

| Flow | Archive when |
|---|---|
| engineer | its PR merged: its run finished at ready |
| 10x-engineer | its run finished. Until then let it work |
| architect | its last PR merged and it asks nothing. It never had a PR: ask the user |

Archive by default, so no idle session is left hanging. Keep one only for a good
reason, such as the user still writing in it. A refusal says what is open:
settle that, or show the user. Never drop work for it.

## Main is red

Merge nothing in that repo until it is green. The first that fits:

- The PR that fixes it is approved: `chief merge` refuses it too. Send the user
  its link, to merge it on GitHub.
- A 10x already works in that repo: tell it. It has its own step for this.
- Else launch one new `engineer` on a new branch, never a round. Its brief holds
  the failed check and the PRs merged last. Tell the user.
