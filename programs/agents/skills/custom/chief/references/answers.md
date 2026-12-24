# Answers

Contents: Explain a question, The user's answer, Tell the agent, Your own
answer, A plan confirm.

## Explain a question

The row's `text` cell is the question, often with its options. Not enough: run
`chief sessions last-text <session>`. Spawn a researcher only when that text
leans on a plan or a rule it does not quote. Then write, simply:

```markdown
**K52 · <repo> · <the question in plain words>**
<why it matters, 1-2 lines. An example of what each choice leads to.>
- **A) <option>** (my advice: <why>)
- **B) <option>**
```

End the list with `Reply like: K52 A, N7 3`. A `parked` question blocks nothing:
say so.

## The user's answer

Store first, then message. A run chief closed takes no answer: revive it first,
as the table says.

```bash
state answer "K52 A, N7 3" --said '<the user's words>'
state answer K52 --other '<the whole answer>' --said '<the user's words>'
```

- Put a comma before each code. `--other` takes one question and never splits
  the text.
- Codes are used again once a question closes. So show the user each line the
  command prints: it names the question that was answered.
- A code several questions share, and a question that was parked or ruled on,
  take the full qid in place of the code.
- Some lines may land while others fail. Fix those and run it again: that is
  safe.

| It prints | Do |
|---|---|
| `answered:` | tell the agent |
| `recorded already:` | nothing new: tell the agent only if you never did |
| `told the agent:` | despite the name nobody told it: only the words were logged, beside work built on the older answer. Tell the agent |
| `child <run>: the answer is NOT recorded there` | run the command again if it says so, else tell that agent |
| no question has this code | chief may have closed its run: find it in your `closed-runs` notes. Run `chief start revive <run>`, which refuses a run the user stopped. Then `chief open` shows the question and its code: answer again, and tell the agent |
| NOT recorded, the `fix:` line names `chief start revive` | run it, then the same command again, and tell the agent |
| NOT recorded, the run finished | the words go in the brief of a round or a new agent (`launch.md`) |
| NOT recorded, any other stop | only the user reopens it: ask |
| its agent has yet to rule on it or forward it | wait |

A correction the user types in the agent's own session does not replace your
answer. Ask the user to give it to you.

## Tell the agent

Reach the owner as `SKILL.md` says, with one of these texts, word for word. Other
wordings were ignored in tests.

The user's answer, also when it replaces yours:

```text
The user answered your question <qid> through chief, the session the user runs agents with. The answer is recorded in your run. Run state show, act on it, then state next.
```

Your own answer. Never say the user gave it:

```text
An answer to your question <qid> is recorded in your run. Run state show, act on it, then state next.
```

When `state show` there says `tell run <child>`, its lead tells the child.

## Your own answer

Answer alone only when all of this holds. Else the user answers.

- You launched the agent. The kernel refuses any other.
- The kind is `Pick`, `Design` or `Scope`, and the question is not parked.
- An exact quote settles this very question: a line of the user in your
  `instructed` log, or a line of a file on the repo's `origin/main`. A
  principle that only leans is not enough. The brief you wrote is no source.
- No "stop acting alone" rule is in force.
- You are not at the spawn cap or near a handover.

Then:

1. Spawn one `second-opinion`, with no `state record` before it. Write its
   prompt by hand, never with `state brief second-opinion`:
   - the full qid, and the question's stored line word for word
   - its options
   - the files to read, by absolute path: it can only read, not search. For an
     `instructed` line, copy it word for word to a new file,
     `<notes>/<qid>.txt`. A file already there may be another run's.
   - never your pick, or a hint of it
2. Line 1 is `READY <qid> <option>` with your pick: record it.

   ```bash
   state answer "K52 A" --quote '<the line>'                 # an instructed line
   state answer "K52 A" --quote '<the line>' --file <path>   # from the repo's top
   ```

   Exit 1 is an outage: run it again.
3. `UNSURE`, another option or any other line 1: the question is the user's for
   good. Never spawn a second one for it, since every opinion must agree.
4. Tell the agent. Tell the user in your next text, marked as your own answer.

The user's answer replaces yours at any time.

## A plan confirm

It is always the user's. List your own answers in that run beside the plan, so
the user can correct them:

```bash
state sql "SELECT data FROM events WHERE run_id = '<run>' AND type = 'answered' AND json_extract(data, '$.decided_by.kind') = 'proven' AND seq NOT IN (SELECT json_extract(data, '$.seq') FROM events WHERE run_id = '<run>' AND type = 'voided')"
```
