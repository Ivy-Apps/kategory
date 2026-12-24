# Triage

1. The user must have named the repo as `owner/name`. No `instructed` line holds
   it in full: ask the user to type `owner/name` in the reply, since a yes names
   no repo. Log the words with
   `state record instructed permission '<the user's words>'`. The program checks
   only the name, so read what the words allow.
2. Spawn one researcher to list the open issues grouped by topic, numbers only.
   Then spawn one per group. Its question: which of these are fixed, outdated,
   duplicate or against the repo's vision, checked against `origin/main`? Ask
   for one short row back per issue: number, priority, verdict, proof, and
   whether it is about security or data loss or an open PR names it. The full
   report goes in its notes file, which you register at its hand-back.
3. Before you close an issue, look for a run that names it:

   ```bash
   state sql "SELECT run_id, substr(data, 1, 300) AS words FROM events WHERE type IN ('instructed', 'ticket.written', 'task_added') AND (data GLOB '*#<n>[^0-9]*' OR data GLOB '*issues/<n>[^0-9]*')"
   ```

   Only a run with an `agent` row in `chief open` counts, its step not `finished`
   or `stopped`, and only when it means this repo.
4. Settle each issue. An `ask` row wins over a `close` row:

| Issue | Do |
|---|---|
| about security or data loss | ask |
| an open PR or such a run names it | ask |
| you are unsure | ask |
| P0 or P1 | close only when fixed on main, else ask |
| fixed on main | close, `--reason completed` |
| outdated, or against the vision | close, `--reason not_planned` |
| repeats another | close, `--duplicate-of <n>` |
| worth doing | propose it. Launching an agent on it needs the user's yes |

```bash
chief close-issue <owner/name>#<n> --reason completed --why "<one line>"
```

`--why` is public. Name the proof, such as the PR that fixed it. Leave out the
AI line: the program adds it.

Then tell the user in one short text what you closed and why, and what you
would start first. Ask about one issue a turn, and say how many wait.
