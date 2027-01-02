# Answers

Read this before you answer or confirm a plan by yourself, and when `chief
answer` prints a line other than `answered:`, `plan:`, the address and the text.

Contents: Odd results, Your own answer, On a permission.

## Odd results

- A code several questions share, and a question that was parked or ruled on,
  take the full qid in place of the code.
- Some lines may land while others fail. Fix those and run it again: that is
  safe.
- `state show` there says `tell run <child>`: its lead tells the child.

| It prints | Do |
|---|---|
| `recorded already:` | nothing new: tell the agent only if you never did |
| `told the agent:` | despite the name nobody told it: only the words were logged, beside work built on the older answer. Tell the agent |
| `child <run>: the answer is NOT recorded there` | run the command again if it says so, else tell that agent |
| no question has this code | chief may have closed its run: find it in your `closed-runs` notes. Run `chief start revive <run>`. Then `chief open` shows the question and its code: answer again, and tell the agent. The revive refuses a run that stopped by itself or by the user: only the user reopens that one |
| NOT recorded, the `fix:` line names `chief start revive` | run it, then the same command again, and tell the agent |
| NOT recorded, the run finished | the words go in the brief of a round or a new agent (`launch.md`) |
| NOT recorded, any other stop | only the user reopens it: ask |
| its agent has yet to rule on it or forward it | wait |

A correction the user types in the agent's own session does not replace your
answer. Ask the user to give it to you.

## Your own answer

This is the rule when no permission of the user covers the question: with one, go
to "On a permission". Answer alone only when all of this holds. Else the user
answers.

- You launched the agent. The kernel refuses any other.
- The item prints a question id and a kind. A question only in a last text has
  neither: show the user.
- The kind is `Pick`, `Design` or `Scope`, and the question is not parked.
- An exact quote settles this very question: a line of the user in your
  `instructed` log, or a line of a file on the repo's `origin/main`. A
  principle that only leans is not enough. The brief you wrote is no source.
- No "stop acting alone" rule is in force.
- You are not at the spawn cap.

Then:

1. Spawn one `second-opinion`, with no `state record` before it. Write its
   prompt by hand, never with `state brief second-opinion`:
   - the full qid, and the question's stored line word for word
   - its options, copied exactly
   - the files to read, by absolute path: it can only read, not search. For an
     `instructed` line, copy it word for word to a new file,
     `<notes>/<qid>.txt`. A file already there may be another run's.
   - never your pick, or a hint of it
2. Line 1 is `READY <qid> <option>` with your pick: record it.

   ```bash
   chief answer "K52 A" --quote '<the line>'                 # an instructed line
   chief answer "K52 A" --quote '<the line>' --file <path>   # from the repo's top
   ```

   Exit 1 is an outage: run it again.
3. `UNSURE`, another option or any other line 1: the question is the user's for
   good. Never spawn a second one for it, since every opinion must agree.
4. Tell the agent. Tell the user in your next text, marked as your own answer.

The user's answer replaces yours at any time.

## On a permission

A `permission` line of the user in force lets you decide what its words cover.
The kernel checks only that the question is open and that your quote is on that
line. The rest is your judgment.

A rule or permission under `useful` prints cut: first run its `state show` line.

- It covers what its words say, for as long as they say. One for a night starts
  when the user says so and ends when the user is back.
- The user is around: ask them.
- A `goal` or a `rule` is no permission, even in clearer words. A "stop acting
  alone" rule in force wins.
- A night permission covers a plan of any size, a 10x's too, and `Pick`,
  `Design`, `Scope` and `Security` questions. A plan with a security topic
  counts too. The list in "A small plan" yields to it.
- An architect's plan is the user's, unless the permission names it. A PR
  approval always is.

Then:

1. Read the whole plan yourself, at the path on the item's `plan:` line. Never
   read only the question or the agent's summary. Never confirm a plan you could
   not read.
2. Judge by the settled design, the merged visions and the issue. On a conflict
   pick the simpler option.
3. Get a second opinion on each 10x plan. On another plan or a question, only
   when you are unsure. See "The second opinion as advice".
4. Record it. Copy the option exactly. The quote is words from one permission
   line, copied exactly, and never with `--file`:

   ```bash
   chief answer "K52 A" --quote '<words of the permission line>'
   ```

5. Tell the agent, with the text it printed. An agent whose brief lacks the swap
   of `launch.md`, The brief, takes only the user's confirm of its plan.
6. Tell the user what you decided, a night's decisions in the morning. Say where
   you went against the second opinion and why. Note both until then.

Never put a standing permission in `--said`: the log would say the user gave
this very answer.

### The second opinion as advice

It is advice, never a gate. Spawn one `second-opinion` as "Your own answer" says,
but its prompt opens with `Advice` and names each file. Never your pick:

```text
Advice
<the full qid, the question's stored line and its options, word for word>
The settled design: <path>
The vision: <path>
The plan: <the path on the item's plan: line>
The user's permission and its limits: <notes>/<qid>.txt
```

- That file holds, word for word, the permission line and each `instructed` line
  in force that limits it.
- Check each of its points yourself. Adopt what is right: you may have the agent
  change the plan first. You stay the authority.
- A disagreement, an `UNSURE` or a failed one never stops the work.

### A small plan

A permission for small plans covers only a plan of an `engineer` that is small,
fits the user's intent and holds nothing of this list. When you are unsure, the
user confirms.

**Always the user's:**

- the kernel, hooks, permissions, the auto-mode policy, CI and secrets
- more complex code or configuration
- each new or changed rule, permission or job text in chief's own skill or
  guide. Wording and glossary fixes there count as small
- a plan with a security topic or an open choice: after the confirm its agent
  decides alone

**A PR the user already approved:** a small fix on it counts as a small plan,
code included, when it fits what they approved. That is the PR's title, What and
acceptance criteria. In an older body it is the goals. The list still wins. Check
the approval first, with the `gh pr view` of `pull-requests.md`, The rows. Both
must hold. When you are unsure, the user confirms:

- The newest review of the approver that decides is `APPROVED`. Their login is
  in `/etc/kategory/approver`. With no such file, the user's own word to merge
  that PR stands for it.
- The PR's base did not change since that approval. This prints the time of each
  change. None may be later than the review's `submittedAt`, or than their word
  where that stands for it. No line means the base never changed:

  ```bash
  gh api --paginate repos/<owner>/<name>/issues/<n>/timeline --jq '.[] | select(.event == "base_ref_changed" or .event == "automatic_base_change_succeeded") | "\(.created_at) \(.event)"'
  ```

### Afterwards

**The user overrules you:** store their words with `--said`, by the full qid. They
replace your answer. Then tell the agent, also when the line says `told the
agent:`.

**The user takes the permission back:** log their words as a `rule`, never as a
`permission`: that would be a new one in force. `<seq>` is the seq of the
permission itself. Without `--replaces` the permission stays
in force.

```bash
state record instructed rule '<the user's words>' --replaces <seq>
```

An answer you already recorded stands until the user overrules it.

**The user confirms it:** list your own answers in that run beside the plan, so
the user can correct them:

```bash
state sql "SELECT data FROM events WHERE run_id = '<run>' AND type = 'answered' AND json_extract(data, '$.decided_by.kind') = 'proven' AND seq NOT IN (SELECT json_extract(data, '$.seq') FROM events WHERE run_id = '<run>' AND type = 'voided')"
```
