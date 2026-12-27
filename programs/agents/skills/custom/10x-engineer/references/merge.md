# Merge loop

One merge at a time. A wake only says where to look: re-read everything live.

## Read

```sh
gh pr view <n> --repo <owner>/<repo> \
  --json state,isDraft,baseRefName,headRefOid,mergeable,reviews,comments
gh pr checks <n> --repo <owner>/<repo>
gh api repos/<owner>/<repo>/compare/<base>...<headRefOid> --jq .behind_by
gh api 'repos/<owner>/<repo>/commits/HEAD/check-runs?per_page=100' \
  --jq '[.total_count, ([.check_runs[] | select(.conclusion == "failure" or .conclusion == "timed_out")] | length)]'
```

`gh pr checks` exits 0 when green and 8 while pending. Read the SHA first, so a
later push fails the merge instead of slipping past the check. The last command
gives `[all, failed]` checks on the default branch's head. `all` at 0 means CI
does not run on push, so the base is unknown: SKILL.md's Base says how to treat it.

## Gates

A PR based on an epic needs only two things. Its task is in review with no live
agent. The PR is ready and free of conflicts. In conflict: Rebase.

Every other PR takes the table. Every gate must hold for the SHA
you read. Rulesets enforce the approval count only: they do not require CI, and they keep an approval across later pushes.

| Gate | Holds when | Otherwise |
|---|---|---|
| Open | `state` is `OPEN`, `isDraft` false | Merged or closed: Wakes. Draft: `state ask --kind <K>` |
| Approved | the user's latest non-`COMMENTED` review is `APPROVED`, on this SHA or on one its merge-safe heads chain to it | Ask for approval |
| Green | `gh pr checks` exits 0 with at least one check, or the PR has no check and a recorded answer or ruling accepts that | SKILL.md's CI |
| Base | `failed` is 0, or this PR is the base fix | SKILL.md's **Base** under Failures, as for a red PR, then take the next PR |
| Current | `behind_by` is 0 and `mergeable` is not `CONFLICTING` | Rebase |

An epic's PR that is red or conflicting takes SKILL.md's **Red epic** instead.

Only the user's review counts, read from `reviews`, never a comment. A push
after approval needs a new approval, unless the merge-safe heads chain it. A
PR to `main` never skips the Approved gate.

## Merge

Run the one command that fits the PR:

```sh
# the PR of an epic-fix-<name>-<n> task
gh pr merge <n> --repo <owner>/<repo> --merge --match-head-commit <sha>
# any other PR
gh pr merge <n> --repo <owner>/<repo> --squash --match-head-commit <sha>
```

A squashed `epic-fix` drops the default branch as a parent, and the conflict
comes back.

`mergeable` may read `UNKNOWN`: read it once more before acting. Still
`UNKNOWN`: merge anyway, GitHub refuses a conflict. A refused merge: read again
from the top. Refused twice: `state ask --kind Stuck`.

## Rebase

An epic and an `epic-fix` PR merge their base in, never a rebase. An epic takes
the call in After each merge, step 3, then step 6, and nothing below. For an
`epic-fix` PR, the ci-fixer's prompt says `git merge origin/<base>` and a
plain push.

Through a fresh ci-fixer in the task's worktree, in `references/brief.md`'s form,
given the live `headRefOid`. On its hand-back,
with `<new head>` read live, compare yourself:

```sh
git -C <worktree> fetch origin <base> <branch>
git -C <worktree> range-diff origin/<base>..<old head> origin/<base>..<new head>
git -C <worktree> rev-list --merges origin/<base>..<new head>
```

- Every range-diff line `=` and no merge commit, which range-diff skips: clean.
  Add the line `<old head> -> <new head>` to the task's merge-safe heads,
  `~/.10x/<run>/reports/<task>-heads.txt`. Approved then passes
  without a new approval only if the chain reaches an approved commit.
- Anything else: code changed, so no chain. If the Approved gate asks for a new
  approval, say what changed.

Either way, `state record task head <id> <new head>`, then SKILL.md's CI.

## After each merge

GitHub sends no webhook when a base advance makes a PR conflict, so check it
yourself:

1. Confirm `state` is `MERGED`. `state record task <id> merged <url>`, notify;
   a PR from a child's `AWAIT merge`: resume that child with "Merged
   `<PR>`.", and it runs `state record task <id> merged <PR>`, then
   `state next`. A task based on the merged one now builds on that one's
   base: `state task change <id> --base <base>`. Its open PR still targets the merged branch: retarget it,
   `gh pr edit <n> --base <branch>`, `<branch>` the new base's branch.
2. `git -C <clone> worktree remove <path>`, then
   `git -C <clone> branch -D <branch>`, with `<clone>` as `references/brief.md`
   defines it.
3. After a base fix, merge the default branch into each live epic of that repo:
   `gh api repos/<owner>/<repo>/merges -f base="<the epic's branch>" -f head=<default>`.
   A 409 is a conflict: Red epic. Else fetch and run
   `git -C <clone> rev-list --parents -n 1 <new head>`. The merge is clean if
   its parents are the old head and a commit of the default branch: add
   Rebase's line to `~/.10x/<run>/reports/<epic>-heads.txt`. An epic whose
   final PR has an agent is skipped: the Current gate catches it.
4. Read `mergeable` for each other open PR of a live task in that repo. A
   `CONFLICTING` PR gets a rebase, and after a base fix so does each PR red on
   the base, at once. A task with an agent is
   skipped: the Current gate catches it. One merely behind waits for its turn, so CI
   does not run for nothing.
5. An epic child: update the epic draft's task table. Dispatch what the merge
   unblocked.
6. For each epic this merge or step 3 changed, start `pr-ci-wait` on the
   epic's PR, if none runs and no fix is open. It ends `red` or `conflicting`: Red epic.

Then take the next PR that may merge.

## Wakes

GitHub sends no wake for a review or a comment. The loop runs at each wake
you get: a CI result, a hand-back or the user's message, such as
"approved". The Read finds:

- `APPROVED`: this loop for a task in review. One in CI gets here once green.
- `CHANGES_REQUESTED` or a new comment from the user: triage it like a hand-back.
  What it needs goes to a fresh fixer, then SKILL.md's CI, then the Gates.
- PR merged by hand: After each merge. Closed unmerged:
  `state record task <id> parked closed unmerged --pr <url>`, notify.
