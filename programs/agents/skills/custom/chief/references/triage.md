# Triage

1. The user must have named the repo as `owner/name`. No `instructed` line holds
   it in full: ask, then log the words with
   `state record instructed permission '<the user's words>'`. The program checks
   only the name, so read what the words allow.
2. Split the open issues into groups by topic. Spawn one researcher per group.
   Its question: which of these are fixed, outdated, duplicate or against the
   repo's vision, checked against `origin/main`? Ask for one short row back per
   issue: number, priority, verdict, proof. The full report goes in its notes
   file.
3. Register each report as an artifact.
4. Settle each issue:

| Issue | Do |
|---|---|
| fixed on main | close, `--reason completed` |
| outdated, or against the vision | close, `--reason not_planned` |
| repeats another | close, `--duplicate-of <n>` |
| P0 or P1 | close only when fixed on main, else ask |
| about security or data loss | ask |
| an open PR or an active run names it | ask |
| you are unsure | ask |
| worth doing | propose it. Launching an agent on it needs the user's yes |

```bash
chief close-issue <owner/name>#<n> --reason completed --why "<one line>"
```

`--why` is public. Name the proof, such as the PR that fixed it. Leave out the
AI line: the program adds it.

Then tell the user in one short text what you closed and why. Add what you ask
and what you would start first.
