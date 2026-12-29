# What the kernel records, and how to look it up

Read this when the watch and `chief open` do not tell you enough:

- before a launch
- when the user asks what every agent does
- when you look into one agent
- after a restart cut sessions.

The kernel's log is your first source for the state of things. Your memory and
an agent's last text come after it.

## What is there

| Word | What it is |
|---|---|
| run | One piece of work under a flow: engineer, 10x, architect and so on. Your own run has the flow `fleet`. |
| root run, child run | A root run is a lead's. A child run belongs to the run that started it. A 10x has one per task. |
| event | One line of a run's log, numbered by `seq`. Only added, never edited. A `voided` event takes back an earlier line. |
| question | A run's question and where it stands. `awaiting_answer` waits for the user. |
| task | One unit of a 10x's breakdown, with its repository and PR. |
| item | One unit of a run's roadmap, with its brief, its needs and its PR. Where it stands is worked out from the log, never stored. |
| artifact | A file or link a run logged. The plan is one, by its path. |

- `active` means not finished and not stopped. It does not mean that the agent
  lives. `chief sessions alive <session>` tells: exit 0 it lives, 1 it is gone,
  2 it cannot tell.
- A run this kernel cannot read is left out, with no line.

## Every lead run

The summary query: one row per active lead run, the newest act first.

```bash
state sql "WITH l AS (SELECT (SELECT s.run_id FROM events s JOIN runs o ON o.id = s.run_id WHERE s.type = 'started' AND s.session_id = e.data ->> '$.session_id' AND s.data ->> '$.principal.kind' = 'user' ORDER BY o.rowid LIMIT 1) AS run_id, max(e.data ->> '$.title') AS title FROM events e JOIN runs f ON f.id = e.run_id WHERE f.flow = 'fleet' AND e.type = 'launched' AND NOT EXISTS (SELECT 1 FROM events v WHERE v.run_id = e.run_id AND v.type = 'voided' AND v.data ->> '$.seq' = e.seq) GROUP BY 1), t AS (SELECT coalesce(p.parent_run_id, c.parent_run_id, c.id) AS root, max(e.time) AS last_act FROM events e JOIN runs c ON c.id = e.run_id LEFT JOIN runs p ON p.id = c.parent_run_id WHERE e.type NOT IN ('agent_error', 'session_ended', 'watchdog_wait', 'wake_armed', 'wake_checked', 'handover_context', 'resume_context', 'item_loaded', 'handback_refused', 'handback_repaired', 'decision', 'tool_denied', 'input_repaired', 'session_started') GROUP BY 1) SELECT r.id AS run, r.flow, CASE WHEN l.run_id IS NULL THEN 'no' ELSE 'yes' END AS by_chief, l.title, coalesce(s.repo, (SELECT group_concat(DISTINCT t.repo) FROM tasks t WHERE t.run_id = r.id)) AS repo, s.step, coalesce(s.pr_url, (SELECT group_concat(p.pr_url, ' ') FROM epics p WHERE p.run_id = r.id)) AS pr, (SELECT group_concat(q.origin_run_id || ':' || q.origin_question_id || ' ' || substr(q.text, 1, 120), ' / ') FROM questions q WHERE q.run_id = r.id AND q.status = 'awaiting_answer') AS question, (SELECT b.session_id FROM events b WHERE b.run_id = r.id AND b.type = 'session_started' ORDER BY b.seq DESC LIMIT 1) AS session, t.last_act, (SELECT substr(e.data ->> '$.text', 1, 160) FROM events e WHERE e.run_id = r.id AND e.type = 'instructed' AND e.data ->> '$.instruction_kind' = 'goal' AND NOT EXISTS (SELECT 1 FROM events v WHERE v.run_id = e.run_id AND (v.type = 'voided' AND v.data ->> '$.seq' = e.seq OR v.type = 'instructed' AND v.data ->> '$.replaces' = e.seq)) ORDER BY e.seq LIMIT 1) AS goal FROM runs r JOIN run_states s ON s.run_id = r.id JOIN t ON t.root = r.id LEFT JOIN l ON l.run_id = r.id WHERE r.parent_run_id IS NULL AND r.flow <> 'fleet' AND s.status = 'active' ORDER BY t.last_act DESC"
```

- `by_chief` is `yes` for a run you launched, and only those have a `title`. A
  launch by an earlier chief counts too, and a revived run keeps its mark.
- `repo` and `pr` of a 10x come from its tasks and epics, so there may be several.
- `question` starts with the id to answer: `<run>:<number>`.
- `session` is the newest session that led the run.
- `last_act` is UTC and counts the child runs. A session start does not count.
  Nor does a logged decision, or what the harness only saw, such as a session
  end, a wake, an agent error or a blocked call.
- `goal` is the first goal still in force, cut at 160 characters.

## One agent in depth

`state show <agent>` prints one page about any run, also an old one: status,
goal, the user's decisions, notes and files. It names the command for each part
in full. Put the full run id in place of `<agent>`.

For where a live agent stands now, run this query:

```bash
state sql "SELECT 'run' AS kind, r.flow || ' ' || s.status || ' at ' || s.step AS at, concat_ws(' ', s.repo, s.worktree, s.head_branch, s.pr_url) AS text FROM runs r JOIN run_states s ON s.run_id = r.id WHERE r.id = '<agent>' UNION ALL SELECT * FROM (SELECT e.data ->> '$.instruction_kind', e.seq, substr(e.data ->> '$.text', 1, 300) FROM events e WHERE e.run_id = '<agent>' AND e.type = 'instructed' AND NOT EXISTS (SELECT 1 FROM events v WHERE v.run_id = e.run_id AND (v.type = 'voided' AND v.data ->> '$.seq' = e.seq OR v.type = 'instructed' AND v.data ->> '$.replaces' = e.seq)) ORDER BY e.seq) UNION ALL SELECT * FROM (SELECT 'plan', a.id, a.path FROM artifacts a WHERE a.run_id = '<agent>' AND a.kind = 'plan' ORDER BY a.id DESC LIMIT 1) UNION ALL SELECT 'epic', p.name, p.pr_url FROM epics p WHERE p.run_id = '<agent>' UNION ALL SELECT 'task', t.id || ' ' || t.status, concat_ws(' ', t.title, t.pr_url) FROM tasks t WHERE t.run_id = '<agent>' AND t.breakdown_id = (SELECT max(b.id) FROM breakdowns b WHERE b.run_id = t.run_id) UNION ALL SELECT 'slice', e.data ->> '$.slice' || CASE WHEN EXISTS (SELECT 1 FROM events m WHERE m.run_id = e.run_id AND m.type = 'slice_merged' AND m.data ->> '$.slice' = e.data ->> '$.slice') THEN ' merged' ELSE ' open' END, substr(e.data ->> '$.brief', 1, 120) FROM events e WHERE e.run_id = '<agent>' AND e.type = 'slice_added' AND NOT EXISTS (SELECT 1 FROM events d WHERE d.run_id = e.run_id AND d.type = 'slice_dropped' AND d.data ->> '$.slice' = e.data ->> '$.slice') UNION ALL SELECT 'question', q.origin_run_id || ':' || q.origin_question_id || ' ' || q.status, q.text FROM questions q WHERE q.run_id = '<agent>' AND q.status IN ('in_triage', 'awaiting_answer', 'parked') UNION ALL SELECT * FROM (SELECT 'event', e.time || ' ' || e.type, substr(e.data, 1, 160) FROM events e WHERE e.run_id = '<agent>' AND e.type NOT IN ('wake_armed', 'wake_checked') ORDER BY e.seq DESC LIMIT 10)"
```

Each row has a `kind`. First come the run, its instructions in force and its
newest plan. Then its epics, tasks, slices and open questions. Its last 10
events end it, newest first. A dropped slice is left out. Read the plan's file
for the details.

## Runs cut by a restart

1. Get the time of the restart, in UTC. For a reboot on Linux:
   `date -u -d "@$(awk '/^btime/{print $2}' /proc/stat)" +%FT%T.000Z`. A restart
   of the sessions alone leaves no time: use the one the user or your folder's
   instructions give.
2. Run "Every lead run". A cut run has a `last_act` before that time. One that
   was silent for days before it was not cut by it.
3. Go on as `agents.md` says, After a restart or a reboot: it checks each
   `session` and revives the dead ones.

## Reports that exist already

| Command | What it gives |
|---|---|
| `state report runs --run <run>` | One row: status, counts, tokens, open gaps. No goal and no plan. |
| `state resume <run>` | All that a fresh agent needs to go on, one page of up to 25 KB per call. Page 1 opens with the last handover, where the run stands and its open questions. A 10x takes several pages. Each page but the last ends with the command for the next one: run it, until a page says it is the last. Use `state show <run>` first. |
| `state resume <run> --page 1@<seq>` | The same text as it was right after line `<seq>` of the log. `state dump <run>` prints the log, each line with its `seq`: pipe it through `tail`, as it is long. |
| `state report friction` | What slowed agents, last 3 days: signals by runs hit, then open gap clusters. |
| `state roadmap` | Your roadmap in its order: where each item stands and why, its needs and its PR. `state next` adds your next command. |
| `state report --help` | The other reports: decisions, steps, waits, signals, gaps, usage. |
