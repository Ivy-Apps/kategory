# The run loop

## The loop

```mermaid
sequenceDiagram
  participant Lead as Lead agent
  participant State as state (kernel)
  participant Log as Run store
  participant Worker as Subagent
  Lead->>State: state init --notes notes-dir
  State->>Log: append started
  loop until DONE, STOP or HANDBACK
    Lead->>State: state next
    State->>Log: read the run's log
    State->>State: replay the log, record what GitHub and Fuel already decide, advise
    State-->>Lead: one line, e.g. SPAWN implementer --slice S1 background: no
    alt the step is a subagent's
      Lead->>Worker: spawn (a hook records it)
      Worker-->>Lead: hand-back (a hook records its outcome)
    else the step is the lead's
      Lead->>Lead: do the step
      Lead->>State: state record plan.done
    end
    State->>State: is this an arrow out of the current state?
    State->>Log: append the event, or refuse it
  end
```

Every run moves the same way: the lead asks `state` what to do, does it,
records what happened, and asks again. `state` keeps one event log per run:
the next action is a function of the log and the facts read at that moment.
Five things make the loop safe:

- **One step at a time.** `state next` prints one action, or a page of the
  packet while a takeover has pages left. The lead never decides the order
  of steps; the flow's graph does.
- **Recording is checked.** `state record <step>.<outcome>` is refused (exit
  2, with a `fix:` line) unless that outcome is an arrow out of the state the
  run is in and no cap refuses it. A refused step is not stored; the refusal
  is logged as a `Refused` event, so the next read warns about it.
- **Subagent steps are recorded by a hook.** When a worker hands back, the
  `state-handback` hook records its outcome. If no line was recorded, the
  lead pipes the hand-back into `state handback <role>`.
- **Each subagent is a span.** The spawn hook logs `span_started` with the
  brief in full; the hand-back, or a stop with none, logs `span_ended` with
  the hand-back text. The agent binds to its span by its prompt, which the
  hook contract names as `agent.prompt`: at its start, the newest open span
  of its role no agent holds whose brief equals the prompt, else at its
  first later hook that names one. `span_bound` logs the bind. A spawn whose child is a run (a review-lead under an
  engineer, an engineer under a 10x, a delegate) opens a span that is
  telemetry only: the spawned lead's own hooks end it, and the child run's
  hand-back never does. The parent's await counts the child runs alone.
  The spans follow OpenTelemetry's GenAI agent spans:
  - The hook contract's `call` is the harness's tool call id
    (`gen_ai.tool.call.id`). It links a spawn to the agent it started.
  - `status_code` `ok` deviates: OpenTelemetry leaves a success Unset, and
    an export maps `ok` to Unset. A `BLOCKED` hand-back is `ok` too: the
    agent finished.
  - A span's tokens are its own requests only, never its subagents'.
    A count the harness does not report is left out, never 0.
  - `span_started` names the `step` the run was at when it spawned.
    `span_ended` names the `response_model` (`gen_ai.response.model`) when
    the harness reports the model that answered, beside the
    `request_model` (`gen_ai.request.model`) the spawn asked for.
- **Outside facts enter as events.** Before it advises, `state next`
  records what is already decided: the draft PR or its readiness seen on
  GitHub, a skip the Fuel makes, a plan settled by a parent. [`due`][due]
  names the next such event, and [`settledAdvice`][settled] records them
  until none is left. A due event the fold refuses is told
  (`PR sync refused`), not stored.
- **Advice is pure.** [`advise`][advise] reads the run's state and the
  facts, nothing else. [`heldBy`][heldby] holds a hand-back while a worker
  is still at work. Only [`deliver`][deliver] turns the advice into the line
  its reader needs.

```text
state next = load the log -> a page due? print it, log it, stop
                          -> settledAdvice (record due events) -> advise -> heldBy -> deliver
```

## What `state next` prints

After a takeover it first prints the packet's pages, one per call. Page 1
comes from the `state init` that took the run over. Each page ends with
`cd <worktree> && state next`, the last one too: run it until a step comes.

- Pages are due only to the session that took the run over. The log counts
  them, so no hook has to work. A new takeover starts again at page 1.
- `state await` prints a due page before it waits.
- A pipe can cut a page. With a page due and stdout a pipe or `$(...)`,
  `state next` prints no page: it exits 2 and names the command to run
  alone. The call after it prints the page, piped or not.
- `state next --json` prints the step as always and counts no page.

With no page due it prints the step:

| Line | Means | The lead then |
|---|---|---|
| `SPAWN <role> [--task <id>\|--slice <id>\|--reviewer <id>] background: yes\|no` | the step is a subagent's; a 10x names the task, an engineer the slice, a review the reviewer | spawns that role with `state brief`'s text |
| `ASK <Kind> <question>` | the run must ask a question of its own | asks it with `state ask --kind <Kind>` |
| `ASK <question> - <how>` | a forwarded question waits on the user | asks the user, then records `state answer` |
| `RUN state rule <qid> ... \| state forward <qid> - <question>` | a question waits on this run: a worker's, a child's, or its own kept with `state ask --to self` | rules on it, or forwards it up |
| `RUN state retry <task> ... \| state retry <task> --reopen ... \| state ask ... --from <who> ...` | a stopped child or a worker's hand-back waits on triage | retries the task with a new child, reopens the stopped child, or asks about it |
| `RUN <command>` | one command to run | runs it |
| `RUN one option below` | several options, listed below | picks one |
| `PARKED <qid> <why>` | the run's own question is parked above it | waits for the answer |
| `AWAIT <ci\|merge\|worker\|children> <refs>` | the run waits on something outside it | ends its turn; a hook or the parent wakes it |
| `RESUME <child> <with>` | a child run can go on: its answer came, or its CI | resumes that child |
| `STOP <reason> <why>` | the run stopped (`blocked`, `failed`, `replan`, `rounds`, or `closed` by chief): a stop freezes it, for a reopen | reports it |
| `DONE <refs>` | the run reached its end; a line below it prints `state record title "<words>"` | reports what it names (a PR url, notes) and titles the run |
| `HANDBACK <line>` | a run with a caller: its own form of ASK, AWAIT, STOP or DONE | hands back to its caller with `<line>` |

The first line of a step is one action; its first word says what
kind. Each kind is a case of [`Action`][action], printed by
[`deliver`][deliver]. Lines below it give where the run is (`at <state>:`),
the options or outcomes, the Fuel, the meters and the step's task.

An open question stops the timer of a fleet run, which chief leads. So a
worker's hand-back that waits on triage never leads there. The step stays the
hub's own, and each such hand-back is a line below it, oldest first, with the
command that closes it once it is settled:

```text
waits: researcher handed back: NEEDS_DECISION <question> - settled: state void 7 "<why>"
```

Recording the hand-back prints the same line, and so do `state show` and the
resume hook. The kernel never guesses from later words that it is settled.

A run that has a caller cannot talk to the user: a child run of a 10x or
an architect, an engineer's child review run, or a run a spawning agent started. Wherever a top-level run would
print `ASK`, `AWAIT`, `STOP` or `DONE`, such a run prints `HANDBACK` and
the hand-back token its caller reads: `READY`, `NEEDS_DECISION <Kind>`,
`AWAIT`, `BLOCKED` or `FAILED` ([`TokenWord`][tokenword], [`upTo`][upto]).
An `AWAIT` also becomes `HANDBACK AWAIT` when the run cannot be woken.
A lead whose worker is still at work never hands back: it is told to wait
for the worker first ([`heldBy`][heldby]).

In chief's own run, `state next` also prints chief's hub: how many roadmap
items stand where, then each item that is not merged, with why it stands
there and chief's next command. A ready item names what it builds on: main,
or the branches of the items it needs. While the user's autonomous mode is on,
the hub first names the mode and its guide. All of it comes from the run's
log and from how the sessions it started ended, so a fresh session reads the
same lines. With no items and the mode off it prints nothing. `state show`
and every other run leave the hub out.

## The run store

```mermaid
erDiagram
  runs ||--o{ events : "has"
  runs |o--o{ runs : "parent of"
  runs {
    text id PK
    text parent_run_id FK
    text flow
    text notes_dir
    text created_at
  }
  events {
    integer position PK
    text run_id FK
    integer seq
    integer schema_version
    text type
    text time
    text session_id
    text head_sha
    text hook_digest
    text data "one JSON object"
  }
  blobs {
    text sha256 PK
    integer size_bytes
    blob content
  }
```

All runs of a machine user live in one SQLite database,
`$XDG_STATE_HOME/state/kernel-v2.db` (else
`~/.local/state/state/kernel-v2.db`; [`runStore`][runstore]). An older
`kernel.db` beside it is never opened. `events` is the only truth. `runs`
indexes each run's first event. `blobs` holds file content by sha256
([ADR 0023](../adr/0023-append-only-event-store-with-rebuilt-projections.md)).

| Property | How | Code |
|---|---|---|
| Many readers, one writer | WAL mode; a writer waits up to 5 s for another | [`Connection.hs`][connection] |
| Our file only | open reads `application_id` and `user_version` before it writes; another app's file or a newer schema is refused | [`Connection.hs`][connection] |
| No two events share a number | each write is `BEGIN IMMEDIATE`: read, decide, append under one lock; a misnumbered batch throws | [`Events.hs`][events] |
| Append-only | triggers abort every UPDATE and DELETE on the three tables. A line logged in error gets a `Voided` reversal line; replay drops both | [`appendOnly`][appendonly], [`unvoided`][unvoided] |
| Hook records are idempotent | a hook can fire twice; its record is keyed on a hash of the run, agent and message (`hook_digest`), and a second copy is a no-op | [`Source`][source], [`append`][append] |
| Parent and child runs | the first event of a run adds its `runs` row with its parent, in the same transaction; a 10x's engineers, an architect's delegates and an engineer's review run are children | [`Events.hs`][events] |
| The envelope is columns | `seq`, `time` (UTC, 3 fraction digits), `session_id`, `head_sha` and `hook_digest` are columns; `data` is the payload, one JSON object | [`Codec.hs`][codec] |
| Every line reads until its version is dropped | each event type has its own `schema_version`. A line this binary cannot read decodes to `Unknown`: dump reads it, while append refuses, naming its seq and type, and the reason if the owner dropped its version | [`Codec.hs`][codec] |
| Schema migrations | `PRAGMA user_version` counts the migrations applied | [`Migration.hs`][migration] |

To look inside a run, or keep what a fresh agent needs:

| Command | Does |
|---|---|
| `state show` | prints where the run is and what it holds: step, facts, questions, rulings, gaps |
| `state show --find <words> [--since <RFC 3339 or date>] [--until <RFC 3339 or date>]` | lists the 20 past runs that match these words best, in any repo: run, last event's time, status, repo, flow, parent, title. The words rank the runs, so one of them is enough. `--since` and `--until` keep the runs with an event in that window: a `--since` date is from the start of that UTC day, an `--until` date that whole UTC day, the end included. It counts the runs it cannot read. With no hit it prints a `state sql` query over every stored text |
| `state dump <run>` | prints the run's raw rows, as JSON Lines: one object per `events` row, every column but `position` (store-internal append order) a key, `data` as stored |
| `state pending` | prints the questions awaiting an answer |
| `state answer "<code> <answer>, <code> <answer>" --said "<the user's words>"` | chief only: writes the user's answers into the root runs that asked, then down to each child that asked. A question is named by its code (`chief open`) or full qid; with `--other "<answer>"` the text is one answer. Every question is resolved before the first write. It replaces chief's own answer; the user's earlier, different answer stands and the words are logged beside it. `state show` in the run says who decided. The same command again logs nothing new |
| `state answer "<code> <option>" --quote "<line>" [--file <path>]` | chief only: its own answer to one open question. When the quote is on a permission line of the user in force, that is all it takes: any run, any kind, a plan confirm included, and no second opinion is needed. A quote on the autonomous mode's line in force does the same, and also answers a parked question and one its agent has not handed up yet. For a run's own plan the answer keeps the plan's path and sha256, which the kernel reads itself. Without a permission it takes only a Pick, Design or Scope question of a run chief launched, on proof: the quote stands in the user's own words in chief's run, or with `--file` in a file of the asking run's repo on origin's main, and each `second-opinion` agent that handed back on the question must agree. Anything else is refused and goes to the user. It is written down the same way, and the user's later answer replaces it. A check on chief's mistakes only |
| `state tasks` | prints each request's card, then each child run, with resume advice for a stopped one |
| `state render mermaid --flow <f>` | prints the flow's graph (the flow, not one run's walk through it) |
| `state init --goal "<goal>"` | logs `started` with the git top as `worktree` and `origin`'s GitHub `owner/name` as `repo`, then the goal word for word as an `instructed` goal |
| `state init --notes <dir> [--parent <run>] [...]`, run again | rejoins the live run of that notes dir. A run handed over and not taken over since, or with pages left, is taken over: it logs `taken_over` and prints page 1. So a respawned child lead gets the packet from the `state init` line in its old prompt |
| `state init --resume <run> [--reopen "<why>"]` | takes the run over from any worktree. While the worktree the run is placed at still is one, the run stays there and the output prints `cd <it>`: only `state move` moves it. A run whose worktree was removed moves to this one and logs `worktree_moved`; a child whose own worktree was removed is refused, naming the `git worktree add` that brings it back. It restores the registered files its notes dir lost, binds the session, logs `taken_over` and prints page 1 of the packet; `state next` prints the rest (above). Piped, its page 1 does not count, and `state next` prints it again. A stopped run is refused unless `--reopen` names why: then `reopened` is logged first, in the same transaction, and the run goes on where it stopped. A live run given `--reopen`, or a finished run, is refused |
| `state move <dir>` | logs `worktree_moved`: the run now lives in that worktree |
| `state artifact <path\|url> --kind <k> --tier core\|useful\|archive [--span <seq>]` | logs `artifact` at that tier, made by that span when `--span` names one. With no `--tier` it exits 2, logs nothing and prints one `fix:` line per tier. The kernel tiers its own: a plan `core`, a transcript `archive`, a snapshot its source's. A file's bytes are a snapshot in `blobs` (up to 1 MiB, never a transcript's); a handover and the run's end snapshot each registered file that changed |
| `state show <run>` | prints one page about any past run, also one whose log no longer replays: status, dates, repo, title, links, goal, the user's decisions, notes and files. A long list keeps its newest rows and names the command for the rest. A run with a row this `state` cannot read is refused, exit 2 |
| `state show <run> decisions\|notes\|files\|agents\|events [--page <n>@<seq>]` | prints that part of any run in full, in pages of at most 25,000 bytes. Each page but the last ends with the command for the next one, cut at the same log line, so later events change no page |
| `state show <run:seq> [--page <n>@<seq>]` | prints that line or file in full, a line longer than a page in pages, a file whole: a file's stored bytes, a URL, the text of a note or an instruction (with the question and reply it is about, if any), a user's message, a fact with its source, the agent whose report held it and the commit it was saved at, an agent's brief and then its hand-back, or the line that voided it, a blocked call without its command and reason, which only `state dump` and `state sql` print, any other line as its row in `state dump`. A voided line also says so on stderr, naming the line that voided it. In a run with a row this `state` cannot read, the hand-back is said to be not known and no line is marked void. Exit 3 when a file's bytes were not stored, 4 when there is no such line. With `--find`, `--since` or `--until` it is refused, exit 2 |
| `state note --topic <t> --tier core\|useful\|archive "<text>"` | logs `note`, context for a fresh agent, at that tier: `core` a fresh agent must read, `useful` it reads when it helps, `archive` kept for the record only. With no `--tier` it exits 2, logs nothing and prints one `fix:` line per tier |
| `state retier <seq> --tier core\|useful\|archive` | logs `retiered`: the item at that seq moves to that tier, and the latest retier wins. A note or artifact takes any tier. A user's instruction starts as `core`, a replacement too. A rule, a permission or an old goal may move to `useful` and back: it stays in force, and a moved permission still proves the user's yes. In a fleet run a goal goes to `archive` too: `state resume` leaves it out, and a later retier moves it back. The current goal never goes to `useful`; a fleet run's is its newest goal in force that is not archived. Any other move or seq is refused, with a `fix:` line per tier when the item may take more than one. A log with no tier on a note or artifact reads it as `useful` |
| `state handover --reason context\|user\|crash --summary "<s>" --next "<step>"... [--reviewed]` | logs `handover`, after a fresh snapshot of each changed file; names each file it could not read, then prints `resume with: state init --resume <run>`. A run the user started with no goal, or a written plan not registered, is refused with one `fix:` line per missing item, and nothing is logged. A context handover that passes these checks but has no `--reviewed` hands nothing over: it logs nothing and exits 0. It prints one short list, so the agent can `state retier` first: core's size in tokens and pages, a line for each item that can move, newest kept, with its seq, tier and cost, a count of the older ones and of the archive, and the command that sets the title. Its last line is the handover command with `--reviewed`, with slots to fill in when the typed one is long. A user or crash handover ignores `--reviewed` |
| `state epic open <name> --repo <owner/name> --branch <b>`, `state epic ready <name> --pr <url>`, `state epic merged <name>` | logs `epic_opened`, `epic_ready`, `epic_merged`: an epic opens, its final PR opens, it merges. `ready` again names a replacement final PR; `merged` again succeeds, as the goal holds. Every other move is refused |
| `state task add <id> <title> --base <base> --branch <b> --fuel <f> [...]` | logs `task_added`: at the breakdown step it drafts the plan, past it the task joins the plan. An id the run ever used, dropped included, is refused, and so is an unknown dep or a cycle (`task_cycle`). `state task add --help` lists the flags |
| `state task change <id> [--base <base>] [--after <task>,...\|none] [...]` | logs `task_changed`: each flag given replaces its field, at any step; a cycle is refused `task_cycle` |
| `state task drop <id>` | logs `task_dropped`: the task leaves the breakdown. Refused while its child runs, or while a live task depends on it or takes it as its `on_task` base |
| `state record breakdown.done` | closes the breakdown over the tasks added; refused with none added |
| `state slice add <id> [--after <id>,...\|none] <brief>`, `state slice change <id> [...]`, `state slice drop <id>` | an engineer's slice graph, edited at any step. A change once a worker was sent makes the brief's next version. A used id, an unknown dep or a cycle is refused. A drop is refused while an implementer runs on the slice or a live slice waits on it |
| `state slice worktree <id> <path>` | logs `slice_worktree`: the slice's worktree, an absolute path, recorded after `git worktree add` and before its implementer's spawn. Each worker's span then records that worktree with its `base_revision` at spawn and its `head_revision` at end. With none recorded, a `Worktree:` line in the prompt names it, else the run's own worktree. A missing directory records no checkout |
| `state slice merged <id> <sha>` | the slice's branch merged into the PR branch at that commit. Slices that wait on it can start. The merge that settles the last live slice ends the `implementers` await. It stores the slice's `files`, `lines_added` and `lines_removed`, counted from its first worker's base to its last worker's head; with no recorded commits it stores none |
| `state slice spawned\|stopped <id>`, `state reviewer spawned <id>` | the lead's record of a worker's spawn or stop, when the hook missed it |
| `state requirement add --source <source> <text>`, `state requirement change <id> <text>`, `state requirement drop <id>` | a requirement `R<n>`, edited at any step. A change makes its next version; a dropped id is never used again |
| `state requirements` | prints the run's requirements; a review child's are its parent's |
| `state reviewer drop <id>` | drops a requirement group's reviewer `G<n>`: its id is never used again |
| `state concern raise <id> < <file>` | at triage, logs a `finding` for each finding block on stdin, written as a reviewer's `## Findings`, under the concern's reviewer and shard, each naming the concern as `from_concern`: that settles it. Empty stdin, a block that does not read, an unknown concern or one raised or dropped already is refused, and nothing is logged. `--decide <id>=dropped:<reason>`, with an optional `--note <id>=<text>`, on `triage.done` drops one instead, as `concern_dropped` |
| `state reviewers --fuel <f> --tier <t> [...]` | prints the locked reviewers a review spawns, by the rule a review run seeds them with |
| `state init --flow review --pr <url>\|--base <ref> [--parent <run>]` | starts a review run of a PR or of the diff from a base: standalone, or as a child of `--parent` |
| `state record task head <id> <sha>`, `state record task <id> delivered <pr>` | logs `task_head` and `task`: the task's branch is at that commit, its work is done and its PR is left open for the user |
| `state record instructed <goal\|scope\|rule\|permission> '<words>' [--replaces <seq>]` | logs `instructed`: the user's instruction word for word; `--replaces` retires an earlier one. `goal` only when the user changes the goal. `state record --help` glosses each kind and says which row holds which fact |
| `state record decision '<words>' [--important]` | logs `decision`: what the lead decided without the user, word for word, in a stopped or finished run too. `--important` marks one that is risky or hard to undo. The reply prints the decision with its weight, as a mistyped flag becomes part of the words. Never an unfixed security hole: tell it in the session |
| `chief autonomous on\|off '<words>' [--replaces <seq>]` | chief only: switches the autonomous mode, in which chief answers every open question itself. `on` logs the user's words as the mode's line in chief's run, `off` logs them as a rule that replaces it. `on --replaces` also ends a rule that no longer holds, such as "stop acting alone". Run twice, it logs nothing more. The mode's line permits answers, and one act more: `chief admin --order` takes it for a prompt that ends with exactly `Roadmap deploy of <item>.`, once that item's deploy is logged as requested, and while it is not live or parked. No issue is closed on its words. No other command logs the mode |
| `state roadmap` | prints the run's roadmap in its order: each item, where it stands and why, what it needs and its PR |
| `state roadmap add <item> --brief <run>:<seq> --role engineer\|10x-engineer [--issue <url>] [--after <item>,...\|none] [--until merged\|live]`, `state roadmap change <item> [...] [--pr <url>] [--first]`, `state roadmap drop <item>` | edits the run's own roadmap, in any run. A change replaces each field given, and `--first` moves the item to the front. A used id, an unknown need or a cycle is refused. So is the drop of an item that another one needs, that merged, or that was started and has its PR open |
| `state roadmap take <run>` | adds the new items of another run's roadmap to this one, all or none. An item already here stays as it is, and what differs is printed. It is refused when a new item was started, merged or left open in that run |
| `chief roadmap draft <item> --repo <owner/name>` | chief only: opens the item's empty draft PR and sets it on the item. Run again, it makes only what is missing |
| `chief roadmap park <item> --needs-user "<step>"\|--failed "<why>"`, `chief roadmap retry <item> --user-did '<words>'\|--changed "<what>"`, `chief roadmap leave-open <item> "<why>"`, `chief roadmap deploy <item> requested\|live` | chief only: logs what became of the item. A parked item waits until `retry` says that the user's step is done, or what changed since it failed. `leave-open` keeps its finished PR open at that head, so items that need it can start on its branch. `deploy` counts for an item that is done once live |
| `chief start item <item> --repo <dir> --fuel <f>` | chief only: starts the item's agent on its draft PR, with what the item builds on merged into that branch first. Run again once its run is over, it starts a fresh agent on the same branch. A parked item is refused ([the cap on starts](GUARDRAILS.md#fuel-and-caps)) |
| `chief merge <url> [--judged <head> "<why>"]` | chief only: squash-merges an approved PR at the head it read. The PR of a roadmap item is refused while an item it needs, or whose code its branch holds, is not merged, and then while its branch lacks the final head of a merged one |
| `state record fact '<words>' [--source <where>]` | logs `fact`: a finding of the lead's own, word for word, with where it was found. The same words twice in a run are logged once, and the reply says so. The hand-back of a researcher, skeptic or spike logs its own, but in a review run: each numbered line with the lines that continue it, then the other lines as one. The lead is told the numbers and shown the other lines |
| `state record user_needed '<text>' [--blocks t3,t4] [--url <u>]`, `state record user_needed <run:seq> --done [--note <n>]` | logs `user_needed` the moment the user must do something by hand, and `user_needed_done` in the need's own run once it is done. It tells no one: still ask or hand back |
| `state record title "<words>"` | logs `titled`: the run's title, on one line, on a live run or after its end. The newest one not voided wins |
| `state record stopgap <key> <json>\|--unset [--task <id>] --reason <r>` | logs `stopgap_set` or `stopgap_unset`: a keyed value read back later, `--unset` when it ends. Last resort: only when no typed command fits; prose context is a `note`. Never a secret. The value is I-JSON (RFC 7493), at most 1024 bytes; the kernel never reads it |
| `state record gap --source <harness\|code\|setup> --kind <k> --severity <s> "<text>" [--area <a>] [--evidence <ref>]` | logs `gap`: friction the run hit, the source naming who owns its fix. Then prints up to 3 open gaps of the same source like it (code and setup ones of the same repo only), each as `similar: <run:seq> <score> <text>` with its `fix: state gap same <new> <root>`. A worker's hand-back `Gap: <source> <kind> <severity> <text>` line logs one too; a line without a valid source is not logged, and recording the hand-back prints it with a `fix: state record gap` line |
| `state gap proposed\|fixed <run:seq> --pr <url>`, `state gap wontfix <run:seq> "<reason>"`, `state gap source <run:seq> <source>`, `state gap same <dup> <root>` | logs `gap_fix_proposed`, `gap_fixed`, `gap_wont_fix`, `gap_sourced` or `gap_same` on the gap's own run, finished or not. `same` links a duplicate to its root, across runs: the dup must be exactly open, the root neither fixed nor won't fix, and no cycle may form. Linking again to the same root writes nothing. A member shows its root's status; its own `proposed`, `fixed` or `wontfix` is refused, naming its root. `state void` acts only on the run here, so voiding the `gap_same` line undoes a link only on one of this run's own gaps; a link on another run's gap stays |
| `state resume [<run>] [--page <n>@<seq>]` | prints one page of the packet a fresh agent resumes from, and logs nothing. A page is at most 25,000 bytes. A packet of one page prints no page line. Else each page opens with `page <n> of <m>`, repeats the title of a section it goes on with, and ends with the command that prints the next one, `state resume <run> --page <n>@<seq>`; the last page says that it is the last. `<seq>` is a line's number in the log: the packet is as it was after that line, so later events change no page. With no `--page` it prints page 1 as of the log's last line. What an agent needs to act comes first: the take-over command (with `--reopen` for a stopped run), the last handover's summary and next steps, what moved since it, where the run works and the open questions. Then the goal (a spawned lead's is its brief), the user's instructions still in core and every decision, oldest first, then the decisions made without the user (`decided without the user`: important first, then newest first, at most 10, each cut to one short line, then how many more and the command that lists them; a voided one is left out). Then owed work (with what the user must do by hand), epics, tasks with their base, PR and head (a replaced breakdown's too, as they stood), held wakes, open workers, workers `lost at a restart` (listed until a handover; one may have been sent again), blocker gaps, stopgaps, labels, child runs, sessions, the live state and the Fuel rows. Then each core note's text, the plan and the other core files' stored bytes (a file equal to the goal only on a line). Last is what loads on demand. `useful [0.5]` lists each note, file, URL, moved instruction and span (one that ended after the last handover, all of them before one) on a line with its cost in tokens (bytes / 4) and the command that loads it. `archive [0.0]` is a count with its cost and `state dump <run>`. An item over 10k tokens is marked BIG. It ends with the loading rule. With no run named, the run `STATE_SESSION` is bound to, else the live run the run store places at this worktree. The harness's adapter sets `STATE_SESSION` for each shell. Refused, exit 2, with a `fix:` line: a line it cannot read, a `<seq>` past the log's end, a log cut at `<seq>` that stops replaying (the fix is `state init --resume <run>`) and a page past the last |
| `state listener [--port N]` | serves OTLP/HTTP JSON logs on `127.0.0.1`, port 4318 by default, and logs a `usage` row with source `otel` for each `claude_code.api_request` record; a repeat of a request id adds none. It answers 200 after the commit, with `partialSuccess` naming the records it rejected. It refuses a request with an `Origin` header, a Host other than `127.0.0.1:<port>` or `localhost:<port>` (403), a path other than `/v1/logs` (404), a method other than POST (405), a Content-Type other than JSON (415), a body over 16 MiB or one that inflates past 64 MiB (413), and a corrupt gzip or envelope (400); each storing nothing. A busy store answers 503. A store a newer kernel's schema took answers 503, then the listener exits 2. A port already bound exits 1 naming it. Six hours with no request exits 0. A host runs it always by importing `homeModules.state-listener` ([how-to](../KATEGORY.md#run-the-usage-listener-home-manager)) |

To read every run at once, and never to decide (`state next`, `show`,
`tasks` and `resume` read the fold):

| Command | Does |
|---|---|
| `state report <runs\|steps\|signals\|gaps\|waits> [--since <RFC 3339 or date>] [--run <id>]` | prints a fixed report as TSV, header first: one row per run, step visit, signal, gap, or run and step. `--since` keeps rows at or after that time, by each row's own time: a run's is its last event. A date is from the start of that UTC day. `--run` keeps the rows of that run's tree: the run and every run below it. A gap's row names its source: who owns the fix, and a duplicate's row its root's status |
| `state report gaps [--since <RFC 3339 or date>] [--run <id>] [--repo <owner/name>] [--json]` | the gaps report, with two flags of its own. `--repo` keeps the gaps of runs in that GitHub repo, compared case-insensitively; a run with no repo never matches. `--json` prints the versioned report ([`gaps-report.v1.schema.json`](../../kernel/schema/gaps-report.v1.schema.json)): one row per gap with `ref`, `run`, `repo`, `kind`, `source`, `severity`, `status`, `root` and `text`, where `status` is its root's and `root` is its own ref for a root |
| `state report friction [--since <RFC 3339 or date>]` | prints what slowed agents down, from 3 days ago when no time is given. First the model requests only a hook stored, so the listener missed them, but none of the last 10 minutes. Then at most 20 lines of `v_signals` by signal and code, by runs hit. A refusal may be correct. A signal shows its newest detail only when the kernel lists it as safe to print. `stop`, `voided` and `overridden` block nobody, so one line counts them. Then at most 20 open gap clusters by runs hit, and how many more there are. The last line is the `state sql` query of the first ranked line's cases |
| `state report decisions [--since <RFC 3339 or date>] [--run <id>] [--pr]` | prints what agents decided without the user, as TSV, header first: the rows of `v_decisions`, important first, then by time. `--since` and `--run` keep rows as they do for the fixed reports, `--run` the whole tree's. `--run <id> --pr` prints the tree's list as the block of a pull request's body, between two markers that hold the run's id: replace the old block with it, as an edit inside is lost. The block shows words only when every run of the tree is known to have only ever worked in one and the same repository. Else it only counts the lines. It also only counts each whose question is of security. Past half of GitHub's body limit it keeps only the important lines, and counts the rest. `--pr` without `--run`, or with `--since`, is refused |
| `state report review --pr <url> [--json [--sha <sha>]\|--markdown]` | prints the report of the review run started last on that PR: status, head sha, verdict and counts; the verdict is `incomplete` when the review lacks the data one needs (no plan, a failed or unsettled reviewer, under 70% of the files read, a run not finished, or in a pr-review a blocker or major no verifier settled); `--json` the versioned report ([`review-report.v3.schema.json`](../../kernel/schema/review-report.v3.schema.json)): the post plan of the latest stage the run reached, with its run, PR, verdict, `shortfalls`, `uncovered` and SARIF-shaped findings. Its `headSha` is the head the run stored, else `--sha`; with neither, exit 2. `--markdown` the summary the review posts. Exit 0 once the run finished. An active or stopped run still prints its report, with the reason on stderr, exit 3; no review run of the PR prints nothing, exit 3. Run it with the store the review ran in: the launcher sets `XDG_STATE_HOME` |
| `chief open [<owner/name>...]` | chief only, `state chief open` behind it: prints what is open now, over every root run the user started, the sessions that run (but one whose run it cannot read) and GitHub. It appends nothing. One line per row, no header, its first cell the kind: a `question` or a `parked` one, an `unmoved` answer given through chief, an `agent`, the `dead` runs, an open `pr`, and what could not be read as an `error`. `--help` lists each kind's columns. It asks GitHub about the repositories named and those of the PRs the runs handed over. A part it cannot read exits 1, and the other rows still print |
| `chief acts` | chief only, `state chief acts` behind it: prints what chief did for the user, newest first, from its own run's log alone. It appends nothing. One line per act, no header, its first cell the act: an answer, a plan it approved, a message, a merge, an archived or revived run, a closed issue or a launched agent. A merge also shows its roadmap item and who decided: `the user` or `autonomous mode`. The item is `\N` outside the roadmap, and both are `\N` for an old merge that did not log them. `--help` lists each act's columns. A last `more` line counts the older acts it left out |
| `state sql "<select>"` | runs one read-only SELECT on a second, read-only connection and prints its rows as TSV (PostgreSQL COPY text: NULL is `\N`). A write, ATTACH, PRAGMA or recursive CTE is refused as `sql_not_read_only`, a second statement as `sql_not_one_statement`. An unknown column or table is refused as `sql_unknown_name`, and every table and view prints with its columns |

The `v_` views are the read API:

- `v_steps`: each step visit, its length and the agent time in it.
- `v_signals`: each refusal, refused hand-back, refused spawn, blocked call, agent
  error, stop, override, void, extension and stuck question, with its code. A
  blocked call's code is who blocked it; its command and reason are left out.
- `v_sessions`: each harness session of a run, with the lead's
  `request_model` and `provider_name` from its `session_started`.
- `v_spans`: each subagent span with its `conversation_id`
  (`gen_ai.conversation.id`): the run's root session, the lead's, for
  every span, one the spawner started included.
- `v_decisions`: each decision made without the user: a logged one, a lead's
  ruling, or an answer chief gave on its own, but none the user overruled.
  `withheld` is 1 where a public text may not show the words.
- `v_coverage`: each file a reviewer read in a shard of a run's review,
  with its aspect.
- `v_findings`: each finding of a run's review, with its reviewer, its
  severity and the lead's latest call: decision, triage severity or drop
  reason.
- `v_reviews`: each review run, with its PR and the PR's number
  (`change_id`, `vcs.change.id`) or its base, and its diff's
  `lines_added` and `lines_removed`.

Query them before the projection tables, whose shape may change.
`state sql "SELECT sql FROM sqlite_schema"` prints every table and view with
its column comments.

## Replay is a fold

```text
replay g (started :| rest) = the state after every line, less voided lines
fold g s (a <> b)         = fold g s a >>= \s' -> fold g s' b
```

A run's state is never stored. It is rebuilt on each call by applying the
log's events in turn, from the first: a fold. A step event moves the run
along one arrow of the flow's graph, so a log the fold accepts is a valid
walk through the flow ([`Fold.hs`][foldhs]).

- [`replay`][replay] reads a whole log from its `started` line, less each
  void and the line it names.
- [`fold`][fold] continues from a state with more events, so reading a log
  in two parts gives the same state as reading it whole.
- The fold can refuse a line (`Either Refusal`): a log that breaks the graph
  is reported, not silently repaired.

So the same log always gives the same state, on any machine, at any time.
The formal statement is in [CATEGORY-THEORY](CATEGORY-THEORY.md).

## Resume after a crash or a lost context

```mermaid
sequenceDiagram
  participant Old as Old agent
  participant Hook as state-resume hook
  participant New as New agent
  participant State as state (kernel)
  Old-xOld: crash, or context past its warn limit
  Note over Old: context guard: commit, push, state note, state handover
  New->>Hook: session starts
  Hook->>State: record restarted, if agents were at work
  Hook-->>New: state show and state next, as context
  New->>State: state init --resume run
  State->>State: log taken_over
  State-->>New: page 1 of the packet
  loop while a page is left
    New->>State: state next
    State-->>New: the next page
  end
  New->>State: state next
  State-->>New: the same next action, e.g. SPAWN implementer --slice S1 background: no
```

The state is the log, so a new agent rebuilds it by replay and goes on
from the same state.

- **A crash or a new session.** At session start the
  [`state-resume`][resumehook] hook prints the run's `state show` and
  `state next`. While a page of a takeover is due it names that page in place
  of `state next`'s output, and after a compaction it names `state resume`.
  A fresh or resumed session has lost the agents the lead had
  at work, so the hook records `Restarted` and the advice sends them again;
  a compacted session lost none and records nothing
  ([`restartOf`][restartof]). With no binding yet, the hook takes the live
  run the run store places at the session's worktree. No pointer file holds
  it: the store places each run at its start's worktree, then its last
  `worktree_moved`. `state init --resume <run>` binds a new session to
  the run from any worktree, and leaves the run where it is while that
  worktree exists. It logs `taken_over`, and its bind logs
  `session_started` (trigger `init`). It prints page 1 of the packet, and
  `state next` hands out the rest before the next step. The
  old session's next `state` call is denied: it stops.
- **The user's request.** A typed `/<role> <request>` is logged as the
  run's goal when the session binds; `/<role> resume <run>` never is. A
  lead spawned in the background gets its brief as its goal.
- **A context past its warn limit.** The context guard tells the agent
  to hand over ([what it says](GUARDRAILS.md#guards)). For chief the
  `state-context` notice does, at chief's own lower limit. A `state` lead
  enters handover mode there, and may run past the limit while its agents
  hand back. A top-level lead's hard stop lies far beyond, and is no dead
  stop: it is told again to hand over and relay. A `state` lead runs
  `state note --tier core|useful|archive` and `state handover`, which refuses while a run the user started has no
  goal, or a written plan is not registered. A subagent's caller then spawns a fresh one; for a top-level
  lead, a successor session takes the run on, or with none the user runs
  `/<role> resume <run>` in a fresh session, whose first command is
  `state init --resume <run>`.
- **A child run.** A 10x or an architect wakes a child that waits with `RESUME
  <child>`; the parent's log records `Resumed`. A stopped child takes no
  `Resumed` this way: `state record resumed <child>` is refused, and its
  `fix:` names the reopen (A stopped child, below). A task's child whose
  agent handed over gets a `RESUME` too: a fresh agent with the same spawn
  prompt. Its plain `state init` line takes the run over and prints page 1.
- **A stopped run.** A stop freezes the run: its questions (pending,
  forwarded, parked), tasks and place stay as they were. After a stop the
  run still logs a refusal, feedback, what the harness saw, a self-resume's
  step, a gap and its moves, a need's status, a void, an answer coming
  down, a note or an artifact. It logs what the hooks record on their own
  too: a session's start and its restart, a span's start and end, an agent
  ended with no hand-back. Any other event is refused `after_stop`.
  `state init --resume <run> --reopen "<why>"` logs `reopened` and takes the
  run over: after its pages, `state next` gives the action at the step where
  it stopped. Any
  stop reason reopens. A finished run never does: it takes only those logged
  facts, and anything else is refused `after_finish`. Reopening a lead
  leaves its children stopped: the lead reopens each itself (next). One
  table decides all this ([`Lifecycle.hs`][lifecycle], drawn in
  [CATEGORY-THEORY](CATEGORY-THEORY.md#fold-the-log-acts-on-run-states)).
- **A stopped child.** Its lead reopens it under the same id, in the lead's
  worktree: `state retry <task> --reopen --why "<w>"`. It is a retry, so
  it triages the stop as a Stuck question and rules it `reopen`.
  - It takes only the task's latest child, once the lead heard its stop,
    even after the lead asked that stop as a question (`state ask
    --from`). A stop the lead never heard is piped in first with `state
    handback <role>`.
  - It spends a retry, as a new child would: `tries` counts children and
    reopens. With no retry left it is refused, and its `fix:` forwards a
    Stuck question to the user.
  - It writes the child's log first, `reopened`, then the lead's: the
    question, its ruling and `Resumed`. The child's `reopened` is keyed by
    a hook digest of the lead, the child and the seq of the child's stop,
    so a second copy is a no-op. The lead's three are one transaction
    under its lock. A crash between the two logs is finished by the same
    command run again: the child's copy is a no-op, and the lead's three
    are written. Once both are written, the lead's log shows the child
    reopened, so a rerun writes nothing and prints the brief again.
  - It prints the task's brief. Its init line, `state init --resume
    <child>`, rejoins the child in its worktree, where it stopped. The
    lead's `state next` prints `RESUME <child> reopened`.

What the agent remembers is a convenience; what the log says is the truth.
The limits that end a run on purpose are in [GUARDRAILS](GUARDRAILS.md).

## Decisions

[ADR 0014](../adr/0014-pure-core-event-sourced-flow.md) (a run is a pure
fold over an event log in one SQLite store),
[ADR 0016](../adr/0016-hooks-drive-the-state-record.md) (hooks drive the
record; PR state comes from GitHub) and
[ADR 0023](../adr/0023-append-only-event-store-with-rebuilt-projections.md)
(an append-only event store with rebuilt projections). All ADRs:
[ADR 0](../adr/0000-index.md). The flows themselves are in
[FLOWS](FLOWS.md).

[due]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Protocol/Advice.hs#L360
[settled]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Cli/Shell.hs#L1536
[advise]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Protocol/Advice.hs#L455
[heldby]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Protocol/Advice.hs#L1158
[deliver]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Protocol/Advice.hs#L1186
[action]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Protocol/Advice.hs#L312
[upto]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Protocol/Advice.hs#L1259
[tokenword]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Protocol/Handback.hs#L146
[runstore]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Protocol/Binding.hs#L94
[connection]: ../../kernel/engine/Engine/Store/Effects/Impl/Connection.hs
[events]: ../../kernel/engine/Engine/Store/Effects/Impl/Events.hs
[migration]: ../../kernel/engine/Engine/Store/Effects/Impl/Migration.hs
[appendonly]: ../../kernel/engine/Engine/Store/Table.hs
[unvoided]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Fold.hs#L462
[source]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Event.hs#L145
[append]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Fold.hs#L495
[codec]: ../../kernel/run/Run/Codec.hs
[foldhs]: ../../kernel/run/Run/Fold.hs
[replay]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Fold.hs#L434
[fold]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Run/Fold.hs#L486
[resumehook]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/hooks.nix#L13
[restartof]: https://github.com/ILIYANGERMANOV/nixos/blob/1d114af7f556b904900b6aea70b733cabfd3ab32/programs/agents/kernel/src/State/Protocol/Hook.hs#L676
[lifecycle]: ../../kernel/run/Run/Lifecycle.hs
