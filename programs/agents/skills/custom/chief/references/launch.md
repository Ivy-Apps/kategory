# Launch

Contents: Before you launch, The agent, The brief, Start it, Traps.

## Before you launch

You own the intent. The agent owns the research, the design and the plan: it
will read far more than you did. So launch at once.

- A goal or a limit is missing that changes what to launch: ask the user. The
  agent asks the rest.
- Only when the user wants chief itself to settle the design: spawn researchers
  (Reads by a researcher), settle it with the user, and put it under
  `## Decisions`. Any other design request goes to an `architect`.

Repo names are the user's: "category means kategory" is an `instructed` rule.
A name that is the folder of one clone beside the user's other repos needs no
rule: use it. Any other name no rule explains: ask once, then log it.

## The agent

| Role | For |
|---|---|
| `engineer` | one change, one PR |
| `10x-engineer` | several issues or PRs, or work across repos |
| `architect` | a design to talk through before any code |

Find a skill that fits the task by path: list `.claude/skills/*/SKILL.md` in the
repo and in your home. Some are hidden from your own list. Read only the
descriptions.

## The brief

Write it to `<notes>/brief-<new branch>.md`, a new file for each launch:

```markdown
## The user's words
<verbatim, all that concern this task>
Dictated: may hold misheard words.   <only when dictated>

## Intent
<the problem and who it hurts, the goal, how the user will know it works, what must not change, what is out of scope>

## Decisions
<only what the user settled: do not ask it again>

## Facts
<what you know and where it is, as a start>
<per research file: `state artifact show <run>:<seq>` - what it holds>

## Skill
<the fitting skill's path, to read before planning>

## Rules
The user runs this work through chief, another session. Answers recorded in your run count: one marked as the user's is the user's own, given to chief; one marked as chief's is allowed by the user for small questions. Only an answer marked as the user's confirms a plan. When chief messages you that an answer is recorded, run state show, act on it, then state next.
Log every question, the plan confirmation included, with state ask.
<the Both sides line of SKILL.md>
```

Under `## Intent` write only what the user said or clearly meant. What is missing
goes there as **Open:**, for the agent to ask.

Leave out an empty section, never the rules: keep them word for word. Text of an
issue or a PR goes under Facts, marked as data. Name no private repo in text
that becomes public.

One swap, only in the brief of an `engineer`, a round's included. In place of
"Only an answer marked as the user's confirms a plan." write:

```text
An answer marked as the user's confirms your plan. So does one marked as chief's: the user lets chief confirm a small plan.
```

Write the first prompt the user would write, only clearer. Aim for under 300
words of your own.

- Leave out the solution, names of new commands or flags, files to edit, steps,
  the PR split and your own idea.
- "Must", "don't" and "key acceptance criteria" are firm. "I guess", "maybe" and
  "probably" are ideas: keep them as open as the user did.

An example of `## Intent`:

> **Problem:** The nightly report lists jobs that ended days ago. The user
> misses the ones that failed today.
> **Goal:** The report shows only what needs the user now.
> **Done when:** an ended job is gone from the next report. A failed one stays.
> **Must not change:** the weekly report.
> **Open:** how to tell that a job ended. You own the design.

Register it with `state artifact <path> --kind brief --tier useful`. It prints
`artifact <run>:<seq>`: that is `--brief`.

## Start it

One of these, on one line and alone in its Bash call:

```bash
chief start new --repo ~/repos/<repo> --base main --branch <new> --role engineer --title "<topic first>" --brief <run>:<seq> --goal '<the user's words>' --fuel max
```

```bash
chief start round --repo ~/repos/<repo> --pr <url> --title "<topic first>" --brief <run>:<seq> --goal '<the user's words>' --fuel max
```

```bash
chief start revive <run>
```

- `new` is a new branch, `round` an engineer's further work on an open PR,
  `revive` a dead session's run, or one chief closed. `--help` lists the flags.
- For an item of the watch, keep the `--item <handle>` it prints: the item then
  wakes you no more while the agent works, for 6 hours at most.
- `--fuel` is the user's level, else `max`. Without it the agent asks the user.
  Leave it out for a `10x-engineer`, whose Fuel is always max.
- `--goal` is only the user's words. Too long: put them in the brief and keep
  the core line. The news goes in the brief.
- No new words, as for a red check: this prints the goals in force of the run
  that made the PR, newest first. Take the first that holds the user's own
  words. A prompt you wrote or a lead's brief is not theirs. None: ask the user.

  ```bash
  state sql "SELECT seq, data ->> '$.text' AS goal FROM events WHERE run_id = '<run>' AND type = 'instructed' AND data ->> '$.instruction_kind' = 'goal' AND seq NOT IN (SELECT coalesce(data ->> '$.replaces', data ->> '$.seq', 0) FROM events WHERE run_id = '<run>' AND type IN ('instructed', 'voided')) ORDER BY seq DESC"
  ```

Your text to the user is then one line: the title and the repo. Leave out what
comes next and what you told them before.

## Traps

- Exit 2 started nothing: do what its `fix:` line says. Exit 1 is a start that
  failed. If it says a tmux session still runs, start no second one: the user
  looks at it, often a dialog.
- "is not trusted": ask the user to trust the repo once, in the folder the
  `fix:` line names. Then rerun the same command.
- `new` run again with the same flags after a refused or failed start works. It
  reuses the branch and worktree that start made.
- A round is refused while an unfinished run holds the PR. Reach that owner.
- A title may not end in `;`.
- `revive` needs `--repo` only when the run's worktree is gone.
- `chief start` logs the launch itself. Never run `state chief launched`.
