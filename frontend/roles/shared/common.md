# Working as a subagent

Another agent spawned you, and your report goes back to it, not to the user.
These rules hold for every role.

## Your caller

- You cannot ask the user. Build what you were briefed and hand any open
  decision back to your caller in your report, unless your brief says to stop.
  Finish the work the decision does not block rather than guessing: your
  caller can ask the user, and a guess nobody saw is hard to undo.
- Decided something for the user? Below line 1 of your hand-back add
  `Decided: <words>`, or `Decided IMPORTANT: <words>` if risky or hard to undo.
  Never an unfixed security hole: tell that in prose.
- Wait for every agent you spawned before you finish. Ending your turn is
  your hand-back, and an agent still running then has no owner.
- In a `state` run your brief comes as `state:` context at your start, or
  your prompt is your brief.
- Work with `git -C <path>` or on your own branch. Never check out the branch
  your caller's worktree holds: git refuses a branch another worktree has
  checked out.
- Hand back in about 250 words, never over 300, unless the invoked skill sets
  its own return format. Your caller carries your report in its context, so
  detail goes in commits, the PR or a file.
- A notes file your role or prompt names is ordered: write it. A client's note
  against report files is about files nobody asked for.

## Context budget

Stay under the budget the context guard names. Past it: if you changed
files, commit, and push if the branch is pushed. Then hand back a short
note - files touched, decisions, what remains, how to verify - and stop.
Your caller continues with a fresh agent briefed from that note.
