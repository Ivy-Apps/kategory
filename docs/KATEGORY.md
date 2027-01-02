# claude-kategory

`claude-kategory` is kategory's Claude Code build: a harness-wrapper that
runs each task as a state machine. Give `/engineer` a task and it hands back
a pull request. Why it is built this way: [docs/harness/README.md](harness/README.md).

Everything lives in `~/.claude-kategory`, so your own `~/.claude` and
`~/.claude.json` stay untouched.

> [!WARNING]
> Experimental and use at your own risk: agents read files, run commands and
> can send what they read to Anthropic, GitHub and MCP servers. Read the
> [Disclaimer](#disclaimer) first.

Runs on macOS (Apple silicon) and Linux (x86_64, aarch64).

Rather OpenCode on DeepSeek? See [opencode-kategory](#opencode-opencode-kategory).
Or Google Antigravity on Gemini, experimental? See
[antigravity-kategory](#antigravity-antigravity-kategory).

## Prerequisites

- **Nix.** Already installed? Skip this. Otherwise install it with the
  [Determinate Nix installer](https://docs.determinate.systems/), then open a
  new terminal:

  ```sh
  curl --proto '=https' --tlsv1.2 -sSf -L https://install.determinate.systems/nix | sh -s -- install
  ```

- **GitHub login**, so the agents can open pull requests. Already logged in
  with any `gh` (from Nix, Homebrew or elsewhere)? Skip this: every `gh` shares
  the same stored login. Otherwise log in, no `gh` install needed:

  ```sh
  nix run "nixpkgs#gh" -- auth login
  ```

## Quickstart: try it

1. Start it from your own project, the git repository you want the agents to
   work on. One line, nothing to clone: Nix fetches and builds it from GitHub.
   The first launch asks you to log in to Claude:

   ```sh
   nix run "github:Ivy-Apps/kategory#claude-kategory"
   ```

   Keep the quotes: zsh, the macOS shell, treats `#` as a special character.

2. Give `/engineer` one task:

   ```text
   /engineer <task: what you want changed>
   ```

   It researches, asks you each decision as a question, builds the change
   through subagents, reviews it and hands back a pull request with green
   CI.

## Install and update

Liked it? Install `claude-kategory` on your `PATH` once:

```sh
nix profile add "github:Ivy-Apps/kategory#claude-kategory"
```

Keep the quotes: zsh, the macOS shell, can read `#` as a special character.
Unquoted, it may fail with `no matches found` before Nix runs.

Then start it from any project:

```sh
claude-kategory
```

Update to the latest `main` any time:

```sh
nix profile upgrade --refresh claude-kategory
```

`--refresh` makes Nix check GitHub again. Without it Nix may reuse a cached
copy for up to an hour and stay on an old version.

To uninstall: `nix profile remove claude-kategory`.

To work from your phone, install `claude-kategory-rc` too:
[Remote Control](#remote-control-work-from-your-phone).

## What you get

The skills to run, `/engineer` first:
[Where to start](harness/README.md#where-to-start).

It is built for the author's headless "software factory" server. On a laptop
the factory-only parts do not apply: push notifications and PR-activity
wake-ups.

### Headless `claude -p`

After each turn a sleeper waits about 30 minutes, then nudges a stalled
lead. It is on by default. In a headless `claude -p` run it keeps the
process open after the last answer, until the sleep ends. Turn it off for
such a run:

```sh
KATEGORY_WAKE=off claude-kategory -p "<prompt>"
```

Only the exact value `off` turns it off.

## Relay: the next agent opens in a new tab of terminal or desktop HERDR

An agent that runs out of context hands its task over to a fresh one. In
HERDR, the terminal app or the desktop app, the next agent opens by itself. You
install HERDR yourself: `claude-kategory` does not bring it.

| Where you run `claude-kategory` | What happens |
|---|---|
| In a tab of the terminal HERDR app | The next agent opens in a new tab. Focus stays where it is. The old agent ends once the next one has the task |
| In a tab of the desktop HERDR app | The same. The new tab opens in your space. The app [saves your variables](#desktop-herdr-saves-your-variables) |
| Anywhere else | The agent gives you the command to resume in a fresh session, such as `/engineer resume <run>` |

If the relay cannot start the next agent, you get the resume command and the
reason. If it cannot tell, it says to look for a new tab first. An old agent
stays open until the next one has the task.

- **Your own relay:** a value you set in `AGENT_RELAY` is kept. An empty one
  turns the relay off: `AGENT_RELAY= claude-kategory`.
- **Login:** use `/login`, an API key or a provider such as Bedrock. With only
  `CLAUDE_CODE_OAUTH_TOKEN` you get the resume command, as Claude Code hides
  that variable from the relay.
- **Permission mode:** the next agent gets the `--permission-mode` you started
  with. A switch with Shift+Tab is not seen. `--model` and `--add-dir` are not
  passed on.
- **Telemetry:** `OTEL_*` variables from your shell are not passed on. Claude
  Code hides them too.
- **Log:** `~/.local/state/claude-kategory-relay/`, or the same folder under
  your `XDG_STATE_HOME`. It has one `.log` file per handover, with no values of
  your variables.

### Desktop HERDR saves your variables

The relay passes your environment to the new tab, tokens included. The desktop
app saves it in a file:

- **Where:** under `~/.local/state/herdr-core/`, or the same folder under your
  `XDG_STATE_HOME`.
- **Who can read it:** only your user. It is not encrypted.
- **How long:** while the tab runs and about a day after. Longer when HERDR is
  not running.

Revoke a token that may have leaked.

### Dev shells

- The next agent keeps your dev shell: its tools and its variables.
- Our own `git`, `jq` and `python3` come first on the `PATH`, with or without a
  relay. `nix develop -c <command>` gives the project's own.
- An agent that moves to a new worktree keeps the old folder's dev shell. There
  too, `nix develop -c <command>` gives the right one.

## Remote Control: work from your phone

`claude-kategory-rc` runs a Claude Code Remote Control server on your computer.
You work with its agents from the Claude app on your phone. The server opens the
first agent itself, in the folder you start it in. Each agent you start later
from your phone gets its own git worktree.

Run it in a HERDR tab, from your project:

```sh
nix run "github:Ivy-Apps/kategory#claude-kategory-rc"
```

Or install it once, then run `claude-kategory-rc`:

```sh
nix profile add "github:Ivy-Apps/kategory#claude-kategory-rc"
```

It needs three things. If one is missing, it stops and says which:

- **HERDR.** Start it first. The next agent of a relay opens there.
- **A git repository.** Start it from inside one.
- **A claude.ai login.** Run `claude-kategory auth login`. An API key or a
  provider such as Bedrock does not work: unset it first.

> [!WARNING]
> - An agent you use from your phone acts as you. It can use your files and your
>   keys.
> - Agents start in `auto` permission mode. Pass another one with
>   `--permission-mode`.
> - The first agent works in your folder itself. It can change uncommitted work
>   there. Pass `--no-create-session-in-dir` to start without it.

Good to know:

- **In HERDR:** a phone agent shows there only after its first relay. The next
  agent then opens in a new tab, and you can reach it from your phone too.
- **Old chats:** the old chat may stay open on your phone after a relay. Go on in
  the new one.
- **More options:** other arguments go to the server, such as `--name` and
  `--capacity`. Do not pass `--spawn`, `--continue` or `--session-id`: this
  program always sets `--spawn worktree` itself, and they clash with it.
- **After a stop:** start the server again in the same folder within about 4
  hours. Your
  [sessions come back](https://code.claude.com/docs/en/remote-control#resume-sessions-after-stopping-the-server).
  They do not if you started it with `--no-create-session-in-dir`, or ran a
  second server in that folder.
- **After an upgrade:** restart the server. Until then it runs the old version.
- **Stop:** Ctrl-C ends the server. Agents that a relay opened in HERDR tabs run
  on.
- **Sleep on a Mac:** `caffeinate -i -s` keeps an idle Mac awake, only while the
  server runs. Its `-s` part works on power only, not on battery. A relayed
  agent alone does not keep the Mac awake.
- **Closed lid:** the computer sleeps, so your phone cannot reach it.

## What you can change

- **Yours, kept across launches:** login, `settings.json` (`/model`,
  `/config`), plugins and MCP servers (`/mcp`, `claude-kategory mcp add ...`),
  and your own rules in `~/.claude-kategory/rules/`. Put them there, not in
  `CLAUDE.md`, which each launch replaces.
- **Set by Nix on every launch:** the harness skills, roles and `CLAUDE.md`
  (rewritten on disk), and its hooks and guards (passed from the Nix store).
  Agents read the skills, roles and `CLAUDE.md` without a prompt but never
  edit them without asking. The rest of the dir (MCP secrets, history,
  transcripts) still asks before an agent reads it.

## Update

New commits land on `main` often. One command takes the latest:

| You use | Update with |
|---|---|
| Installed | `nix profile upgrade --refresh claude-kategory` |
| Quickstart | `nix run --refresh "github:Ivy-Apps/kategory#claude-kategory"` |
| Remote Control, installed | `nix profile upgrade --refresh claude-kategory-rc`, then restart the server |
| Remote Control, not installed | `nix run --refresh "github:Ivy-Apps/kategory#claude-kategory-rc"` |

## Run the usage listener (Home Manager)

`claude-kategory` makes Claude Code export each model request over
OpenTelemetry. `state listener` receives it on `127.0.0.1` and logs its exact
token counts as a `usage` row.

- **Who needs it:** `claude-kategory` already starts a listener at each
  session start. You need the unit only for an always-on listener, such as
  for Claude Code sessions that run as systemd units.
- **Linux only.** Enabling it on macOS fails an assertion, so you never get
  a silent no-op.

Add kategory as an input of your host flake:

```nix
inputs.kategory.url = "github:Ivy-Apps/kategory";
```

Then import the module and enable it in your Home Manager configuration:

```nix
imports = [ inputs.kategory.homeModules.state-listener ];
services.state-listener.enable = true;
```

- `services.state-listener.package` is optional. It defaults to this flake's
  `state`. Keep it the same `state` your sessions use: one binary, one store
  schema.
- It adds the systemd user unit `state-listener.service`. It runs
  `state listener` on the OTLP/HTTP default port, restarts always and starts
  with your user session.

### Order your sessions after it

For each session unit:

```nix
systemd.user.services.<session>.Unit = {
  Wants = [ "state-listener.service" ];
  After = [ "state-listener.service" ];
};
```

- `Wants=` starts the listener with any session.
- `After=` makes it bind first, so the session's first request lands.

### Verify

After one model request in a session started after the listener:

```sh
systemctl --user status state-listener
state sql "select request_id, session_id, input_tokens, output_tokens
           from usage where source = 'otel' order by time desc limit 5"
```

A row per request means it works.

### Troubleshoot

No rows: read `journalctl --user -u state-listener`.

- **Exit 1, the port is held.** Something else listens on the OTLP/HTTP
  default port. The unit restarts every 5 seconds until that holder exits.
- **Exit 2, a newer `state` took the store.** The unit runs an older `state`
  than your sessions. It loops until the host switches to the new `state`:
  update the kategory input and apply your Home Manager configuration.
- **Exit 0 after six hours idle** is on purpose. The unit restarts it.
- A listener that is down loses no run data. Sessions fall back to hook rows,
  marked `estimated`. Claude Code does not retry a refused export.

## OpenCode: opencode-kategory

> [!NOTE]
> Early. The skills, roles and hooks are there, with a few gaps: see
> [Known gaps](#known-gaps).

`opencode-kategory` is the same harness in [OpenCode](https://opencode.ai),
on DeepSeek models. Same skills, same roles, same `state` program.

### Run it

Set your DeepSeek key, then start it from your project:

```sh
export DEEPSEEK_API_KEY=<your key>
nix run "github:Ivy-Apps/kategory#opencode-kategory"
```

Every skill is also a command. Arguments pass through to `opencode`. Run a
lead agent headless, with no UI:

```sh
opencode-kategory run --agent engineer "<task>"
```

In a CI runner such as GitHub Actions, use the headless flavor below.

### Headless

`opencode-kategory-headless` is for a run with nobody there, such as a CI job:

```sh
export DEEPSEEK_API_KEY=<your key>
nix run "github:Ivy-Apps/kategory#opencode-kategory-headless" -- \
  run --auto "<prompt>" </dev/null
```

- `--auto` allows what would otherwise wait for a yes. Use it only where the
  runner is the sandbox.
- `</dev/null`: `run` reads stdin to its end when it is not a terminal.
- The lead answers every question itself with its recommended option, its
  subagents' questions too. It records each answer with `state`.
- It never ends its turn while work remains and no worker runs. It waits
  for CI in the foreground. A worker always runs in the background: the lead
  ends its turn, and the worker's hand-back wakes it.
- Its final text lists every decision (question, answer, why) and every
  action: commits, pull requests, reviews posted.
- OpenCode's question tool is off.
- The same hooks run as in `opencode-kategory`: see
  [Permissions](#permissions).
- Its data, state and cache live in `~/.opencode-kategory-headless`.

### Review

`review` (binary `opencode-kategory-review`) is the headless flavor for a
pull request review in CI:

- It has no browser QA (Playwright, Chromium, ffmpeg). Its closure is about
  820 MiB instead of 2.9 GiB, so a cold CI runner fetches less.
- It sets `OPENCODE_DISABLE_PROJECT_CONFIG=1`. The reviewed repo's
  `opencode.json`, `.opencode/`, root `AGENTS.md` and root `CLAUDE.md` do
  not load, nor its `.agents/skills` and `.claude/rules`. The flavor's
  `instructions` entry for `CLAUDE.md` then looks
  only in the config dir, not the repo. An `AGENTS.md`
  in a subdirectory still loads once an agent reads a file there: OpenCode
  checks no flag for it.
- Its data, state and cache live in `~/.opencode-kategory-review`.

The flake also exports `state`, the event log of every flow, for a runner
without the harness: `nix run "github:Ivy-Apps/kategory#state"`. The
`review` flavor keeps its store under its own state dir, so point `state`
there to read a review run:

```sh
XDG_STATE_HOME="$HOME/.opencode-kategory-review/state" \
  nix run "github:Ivy-Apps/kategory#state" -- report review --pr <pr url>
```

It exits 0 once the run finished, and 3 while it is unfinished or no run
exists. `--json` and `--markdown` pick the format.

#### Example: review pull requests in GitHub Actions

Call the reusable workflow
[`.github/workflows/pr-review.yml`](../.github/workflows/pr-review.yml) from
your repository. Store your model provider's key as the secret
`LLM_API_KEY`, then add:

```yaml
name: PR review

on:
  workflow_dispatch:
    inputs:
      pr:
        description: PR number to review
        required: true

permissions: {}

jobs:
  review:
    # A called workflow can only lower these, never raise them.
    # Its review job drops to read-only. Only the post, status and
    # failed jobs write.
    permissions:
      contents: read        # checkout of the PR head
      pull-requests: write  # the review and the status comments
      issues: read          # linked issues as review context
    uses: Ivy-Apps/kategory/.github/workflows/pr-review.yml@<full 40-char sha>
    with:
      pr: ${{ inputs.pr }}
      # Optional:
      fuel: max                   # low | balanced | max; caps reviewers, never skips a stage
      lead-model: <model id>      # default: DeepSeek Flash
      worker-model: <model id>    # default: DeepSeek Flash
      noise: |                    # more files to skip, gitattributes globs
        fixtures/
        *.pb.go
      cachix-name: your-cache     # a Cachix cache to pull from
      cachix-push: true           # and push to; needs a write token
      extra-nix-config: |         # other caches, read-only
        extra-substituters = https://cache.example.org
        extra-trusted-public-keys = cache.example.org-1:<key>
      runner: ubuntu-24.04-arm    # the review job's runner; default ubuntu-24.04
      budget-minutes: 60          # the review job's timeout; default 120
      debug: true                 # a live log, and OpenCode's data, redacted
      status-comments: false      # no status comments; default true
    secrets:
      api-key: ${{ secrets.LLM_API_KEY }}
      cachix-auth-token: ${{ secrets.CACHIX_AUTH_TOKEN }} # optional
```

- Pin `@<sha>` to a full commit. It also pins the review tool: the workflow
  runs `nix run github:Ivy-Apps/kategory/<sha>#review`. The latest one:
  `git ls-remote https://github.com/Ivy-Apps/kategory refs/heads/main`.
- `fuel` defaults to `balanced`. `max` runs more review lanes and allows more
  reviewer slots; `low` allows the fewest. No Fuel skips a stage. The lanes
  each Fuel locks are
  [`lockedReviewers`](../kernel/features/facts/review/Facts/Review/Logic/Seed.hs);
  the caps are in
  [GUARDRAILS: Fuel and caps](harness/GUARDRAILS.md#fuel-and-caps).
- The models are `provider/model`. One key serves both, so their providers
  must match: `deepseek`, `anthropic`, `openai` or `openrouter`.
  Both default to `deepseek/deepseek-flash`.
- The review runs the `pr-review` flow and reads the run's end with
  `state report review`, as [above](#review). While the run is unfinished,
  as after a context handover, it starts a fresh session on the same run:
  at most 4 sessions in all. A run still unfinished then posts as
  Incomplete.
- The review skips noise: lockfiles, snapshots, `node_modules/`, `vendor/`,
  `*.min.js`, SQLx query files, generated Go files the pull request adds
  and the like, and what your base branch's `.gitattributes` marks
  `linguist-generated`, `linguist-vendored` or `review-noise`. A
  `-linguist-generated` there keeps a default out. `noise` adds globs, one
  gitattributes pattern per line; `dir/` means the files under it. A line
  with a space or a leading `!` is refused. Files that run, such as
  `gradlew`, are never skipped by default. The defaults apply to files the
  pull request adds too. They live in
  [`Noise.hs`](../kernel/features/facts/review/Facts/Review/Logic/Noise.hs).
- The workflow checks out the pull request with its whole history and
  installs Nix itself. Your dev shell is not used.
- Caches: `cachix-name` for a Cachix cache the review job pulls from, and
  pushes to with `cachix-push: true` and a write token. A private cache needs at
  least a read token. `extra-nix-config` for other caches, read-only.
  Defaults: `cachix-name` empty (no Cachix), `cachix-push` false,
  `extra-nix-config` empty. The secret `cachix-auth-token` is optional.
  The gate and post jobs build the tool from this repository's public
  caches only, never from yours. The status and failed jobs build nothing.
- `runner` is the review job's runner label. Use a Linux runner, x64 or
  arm64, that is ephemeral: the agents run the pull request's code on it. The
  other jobs stay on `ubuntu-24.04`. A label no runner serves leaves the job
  queued.
- One run per pull request at a time: the workflow sets its own
  `concurrency` group, `pr-review-<owner/repo>-<pr>`. A second dispatch
  waits, and a third replaces the waiting one. Do not reuse that group in
  your caller: the same group twice in one run deadlocks.
- `budget-minutes` is the review job's timeout, at least 11. The build and
  the review step time out first, the review 5 minutes before the job, so
  a stuck review still uploads its report, which posts as Incomplete. The
  review step sets `REVIEW_DEADLINE`, its end in seconds since the epoch.
- Reviewers can `git fetch` a private repository: the review job's
  read-only token serves git.
- It posts one review on the reviewed commit: a summary with the verdict,
  plus inline comments. It never approves. A push during the review does
  not stop it: the findings post on the commit the run reviewed. A second
  run on a commit already posted reviews nothing. If the gate cannot tell,
  it warns and reviews.
- The post job runs whenever the review job uploaded a report, whatever that
  job's result, within 45 minutes. A post job that ran out of time fails;
  rerun it and it goes on where it stopped.
- Status comments, on by default, tell the pull request what the run does.
  The status job comments "Review started at `<sha>`, Fuel `<fuel>`" with
  the run's link, or "Review not started: `<sha>` was already reviewed. Push
  a new commit first." The failed job comments "Review failed at `<sha>`"
  with the run's link when the review or post job failed, timed out or was
  cancelled. A failed status comment never fails the run. A fork's pull
  request gets none. `status-comments: false` turns them all off. They use
  `github.token`, so they start no workflow run: a caller triggered by pull
  request comments cannot loop on them.
- Each review uploads the artifact `pr-review-<pr>-<attempt>` for 14 days,
  `<attempt>` the review job's, so a rerun of the post job alone finds it: the
  run store, the lead's notes, `review.json` and `run.log`, the
  agents' output, kept out of the job log unless `debug` is on. The key and
  the tokens are replaced by `*` first. In the run store, the command and the
  reason of each blocked call become `REDACTED`. If that fails, nothing is
  uploaded.
- `debug: true` shows the review lead's output live in the Review step's log.
  It can stay quiet for minutes while reviewers run: their output is not in
  it. **On a public repository anyone can read that log, and only GitHub's
  secret masking covers it**, which misses a key an agent re-encodes. The
  step's own warnings and errors show there as plain text.
- `debug: true` also uploads `pr-review-debug-<pr>-<attempt>`, redacted the
  same way: OpenCode's database and logs, the kernel's bindings and
  `models.tsv`, each session's model, tokens and cost. It holds the
  transcripts, so it is kept 1 day on a public repository and 14 on a
  private one.
- A pull request from a fork is skipped with a notice.

> [!WARNING]
> The review reads the pull request's code, and every shell it runs sees
> the model key.
>
> - The `review` job holds the key and a read-only token. Only the `post`,
>   `status` and `failed` jobs can write, and they hold no key and never
>   check out the pull request.
> - A pull request can change `.opencode/`, `opencode.json` or `AGENTS.md`.
>   OpenCode loads them, and plugins are code. `review` sets
>   `OPENCODE_DISABLE_PROJECT_CONFIG=1`, which skips them, the root
>   `AGENTS.md`, `.agents/skills` and `.claude/rules`. Set it yourself at
>   launch with any other flavor.
> - An `AGENTS.md` in a subdirectory still loads, so a pull request can
>   steer its own reviewer by adding one.
> - The review reads the repo's rules from the pull request's head, so a
>   pull request can rewrite the rules it is judged by
>   ([#793](https://github.com/ILIYANGERMANOV/nixos/issues/793)).
> - Never run it on `pull_request_target` with a fork's code: that runs its
>   code with your secrets. The workflow skips forks for this reason.
> - Anyone who can push can inject instructions, and so can an owner,
>   member or collaborator who comments or opens a linked issue. Other
>   authors' comments and linked issues' titles and bodies are left out of
>   the gathered sources. That is a filter, not a wall: the agent's `gh` can
>   still fetch them.
> - An agent's shell can read the key from its process. Use a low-limit key
>   made for reviews only.
> - The Cachix token is readable too. With a write token, an injected agent
>   can push paths to your cache that your other builds then pull. Prefer a
>   read token and `cachix-push: false`.
> - The artifact upload runs later in the same `review` job, with the
>   runner's artifact and cache token. An injected agent could rewrite that
>   step through `$GITHUB_ENV` or the action's files, and poison the
>   repository's Actions cache.

The review's other gaps are under [Known gaps](#known-gaps).

### Models

| Who | Model |
|---|---|
| Lead | `deepseek/deepseek-v4-pro` |
| `checker`, the one role with a tier | `deepseek/deepseek-flash` |
| Every other role | its spawner's model |

In `review`, `KATEGORY_LEAD_MODEL` sets the lead roles' model and
`KATEGORY_WORKER_MODEL` every other role's. The workflow sets them from
`lead-model` and `worker-model`.

`--model`, a project `opencode.json` or `.opencode/opencode.json` wins over
the lead's model. The roles keep theirs.

### Isolation

- OpenCode's own data, state and cache live in `~/.opencode-kategory`.
- It never reads `~/.claude` or `~/.config/opencode`. OpenCode lists the
  skills in `~/.agents`, and the plugin removes them all.
- Its config is read-only dirs in the Nix store: the harness config and an
  empty global config dir.
- Your project's `CLAUDE.md` still loads. It stacks with an `AGENTS.md`.
- Your project's skills in `.agents/skills` are listed beside the harness's.
- Your project's `.claude/rules` load as Claude Code's
  [path-specific rules](https://code.claude.com/docs/en/memory) do. A rule
  with `paths:` joins the result of the tool call that reads or edits a file
  it names. A rule without `paths:` joins the session's first tool result.
  Each loads once per session, and again after a compaction.
- Neither loads when `OPENCODE_DISABLE_PROJECT_CONFIG` is `1` or `true` at
  launch, as OpenCode reads it. `review` sets it. Set it yourself with any
  flavor on a checkout you do not trust.
- Shells it runs get your own config, data and cache dirs back. So `gh` and
  `git` use your login and config.
- `state` keeps its own `kernel-v2.db`, in
  `~/.opencode-kategory/state/state/kernel-v2.db`. Sharing one with
  `claude-kategory` is a follow-up.

### Permissions

- Each role may use only the tools it needs. Everything else is denied.
- The same hooks as `claude-kategory` run, through a plugin: the kernel's
  gate, the guards and hand-back recording. Both flavors run them, the
  headless one too. A hook's deny fails the tool call with its reason.
- Outside the project, every agent may use `/tmp/**`, `~/.10x/**` and
  `/nix/store/**` without asking.
- A skill marked `disable-model-invocation` (such as `grilling`) runs only as
  its command. The model cannot invoke it. This holds for the harness's
  skills only: the model can invoke a project's own skill so marked.
- The lead's instructions reach the lead's session only. A subagent gets its
  role's own, and every session the OpenCode tool glossary.
- A role that may spawn also has `spawn_agents`, the plugin's spawner. In a
  run whose spawns it starts (`state next --json` says `"spawning":
  "spawner"`), it starts every agent the ready list holds at once, and asks
  again as each one ends. It aborts a child at the list's deadline. Each
  child's start and hand-back reach the hooks as a task's would.

A project's own OpenCode config (`.opencode/`, `opencode.json`) loads and
runs, plugins too. So a pull request that changes it runs that change. A later
review pipeline must treat it as code under review. OpenCode can skip it with
`OPENCODE_DISABLE_PROJECT_CONFIG`. Only `review` sets it. Set at launch, it
also skips the project's `.agents/skills` and `.claude/rules`.

### Known gaps

- **Hooks differ from Claude Code's in places.**
  - A subagent's start is its first message. Its stop is its result reaching
    its caller. A subagent's last reply is its hand-back.
  - The context guard acts only once OpenCode has reported a model call's
    tokens.
  - A tool call that fails runs no after-hook: OpenCode sends no
    `afterTool` for it.
  - `opencode debug agent --tool` runs no tool hook.
  - A subagent from an earlier OpenCode run, resumed by its session id, counts
    as a lead.
  - No agent continues another. The kernel spawns a fresh successor where
    Claude Code resumes a reviewer that left files unread. A `subagent` call
    with a `sessionID` continues one, but its hooks are unprobed.
  - OpenCode writes no transcript file. A session has no `transcript_path`
    and no transcript artifact.
  - The adapter reports no `launch_dir`: a run has no origin, so a relay
    would start its successor in the run's worktree. OpenCode never relays.
  - A span names no `response_model`. OpenCode's message model is the
    model it asked for, not the one the provider says answered.
  - No hook runs when a session ends: OpenCode 2 has no such event, so
    `sessionEnded` never fires.
  - No hook runs on a typed command: OpenCode 2 has no hook for one, so
    `promptExpansion` never fires.
  - `toolDenied` covers only our own hooks' denials: OpenCode has no hook for
    its own.
  - A headless lead's (`opencode run`) `agentError` may be lost. OpenCode
    reports a failed session only as an event, with no hook that waits.
    `run` exits about 25 ms later, often before the plugin hands the event
    to the adapter.
  - A stop sends no retry waits: its `waits` is always empty.
  - The lead keeps the agent its first message ran as. Switching agents
    later in the TUI does not change its `lead_role`.
  - Same-role siblings start at once: OpenCode does not hold them for the
    first one's prompt cache.
- **A project's skills and rules load from where OpenCode starts.**
  - A session started in a subdirectory misses them.
  - A session started in `~` lists no skills from `~/.agents/skills`: the
    plugin removes every skill under `~/.agents`. It loads no rules there.
  - A project skill with a harness skill's name replaces it.
  - A pathed rule loads only for a file inside that directory. Claude Code
    has the same limit.
  - A rule loads on a tool call that names one file: read, edit or write. A
    patch of several files, or a read through a shell (`cat`), loads none.
  - A nested `.claude/rules` in a subdirectory does not load. Claude Code
    loads it.
  - A rule linked to a file outside the project does not load. Nor does any
    rule when `.claude/rules` itself links outside the project.
  - A session resumed by a new OpenCode process gets its rules again.
- **`~/.opencode` is always read.** OpenCode has no switch to turn it off.
- **Usage rows miss some requests.** The plugin stores one `plugin` usage
  row per assistant message, read at each stop.
  - A row has no effort: OpenCode does not report it.
  - Title and compaction requests store no row: a plugin sees only their
    session's total, with no request id.
  - A request that fails stores no row: OpenCode reports no tokens for it.
  - A lead that is killed or fails stores no rows: its stop never runs.
  - A subagent that fails stores no rows, even for its calls that
    succeeded: its agent error carries no requests
    ([#109](https://github.com/Ivy-Apps/kategory/issues/109)).
  - A compaction drops a session's earlier messages from what OpenCode
    shows a plugin. The plugin keeps them in memory until the next stop
    stores them. A plugin reload in between loses their rows.
- **Headless answers log as the user's.** `state` has no answerer but the
  user, so the headless lead's own answers are recorded as `by: user`. Its
  final text names them as its own. A `review` run is the exception: its
  lead sits on the review lead rung, which answers every question itself
  and never asks the user
  ([GUARDRAILS](harness/GUARDRAILS.md#who-answers-which-question)).
- **The review is small at `low` Fuel.** Its reviewer slot cap is small.
  Every locked lane reviews every shard, so a big pull request gets few
  shards.
- **The review's agent can read the Cachix token.** With `cachix-name`
  set, the token sits in HOME, and every shell the agent runs can read it.
  The artifact redacts it, but the agent can still send it out. See the
  [warning](#example-review-pull-requests-in-github-actions) above.
- **`cachix-name` drops your `extra-nix-config` caches.** The Cachix
  action's `cachix use` rewrites `substituters` in `nix.conf` and wipes the
  extra ones there
  ([cachix#413](https://github.com/cachix/cachix/issues/413)). The fix,
  [cachix#738](https://github.com/cachix/cachix/pull/738), is in no release
  yet. The workflow's own public caches survive: it sets them in
  `NIX_CONFIG`.
- **The review is not yet proven in a live run:**
  - `job.workflow_sha`, which pins the tool. github.com has it; GitHub
    Enterprise Server does not, and the workflow then fails at once.
  - The resume of an unfinished run with `--continue`.
  - How often GitHub refuses the inline comments (HTTP 422). The post job
    first leaves out a comment on a line GitHub's diff does not show, as on
    a file past the diff limits of a large PR. The summary still lists its
    finding, unless the body's size limit cuts it. On a refusal it posts once more with each comment on its last
    line, if one spans lines. After a second refusal it puts each comment in
    the summary. It waits a second between tries, and a minute after a
    secondary rate limit, at most three times.
  - Whether OpenCode runs the reviewers in parallel. The kernel lets it:
    see [ADR 0025](adr/0025-review-shards-on-the-work-graph.md).
- **Missing tools.** No agent can stop another. No push notifications or
  PR-activity wake-ups: those steps are skipped.
- **macOS.** Shells get `XDG_CONFIG_HOME` set. A tool that reads `~/Library`
  when it is unset reads `~/.config` instead. `gh` and `git` read `~/.config`
  either way.

## Antigravity: antigravity-kategory

> [!NOTE]
> Experimental. It is tested against a scripted model only. A real login and a
> real Gemini are unproven: see
> [What is missing](#antigravity-what-is-missing).

`antigravity-kategory` is the same harness in `agy`, the command line of
[Google Antigravity](https://antigravity.google), on Gemini models. Same
skills, same roles, same `state` program. It does not run on Intel Macs.

### Antigravity: start it

1. Start it from your project and sign in with Google:

   ```sh
   nix run "github:Ivy-Apps/kategory#antigravity-kategory"
   ```

2. Turn off **Enable Telemetry** in `/config`, unless Google may use your
   sessions to improve its products. Google saves this choice
   [with your account](https://antigravity.google/docs/settings/), so the
   launcher cannot set it for you.
3. Give `/engineer` one task.

> [!WARNING]
> Agents read files, write files and run commands without asking you, and with
> no sandbox. The launcher also trusts the folder you start it in. A few things
> are denied, best effort: a push to `main`, and reading known secret files.

Options go to `agy` as they are. A first message goes through `-i`:

```sh
antigravity-kategory -i "/engineer <task>"
```

| Command | Does |
|---|---|
| `antigravity-kategory login` | signs in; `login --status` tells whether you are |
| `antigravity-kategory logout` | signs out |
| `antigravity-kategory usage` | shows your quota |
| `antigravity-kategory models` | lists the models |

No other `agy` command passes. `--settings`, `--gemini_dir`,
`--app_data_dir` and `--log-file` are the launcher's own, so it refuses them.

### Antigravity: headless and review

| Package | For | Differs |
|---|---|---|
| `antigravity-kategory-headless` | a run with nobody there | the lead answers every question itself |
| `antigravity-kategory-review` | a pull request review in CI | also no browser QA, and the project's `CLAUDE.md`, `AGENTS.md` and rules do not load |

Each has its own folder and **its own login**. A `GEMINI_API_KEY` alone does not
sign it in. A one-shot prompt goes through `-p`:

```sh
antigravity-kategory-headless login
antigravity-kategory-headless -p "<prompt>" </dev/null
```

### Antigravity: models

The lead runs on `gemini-4-neon` with effort `high`. Every role runs on its
lead's model. To switch, set `KATEGORY_LEAD_MODEL` or pass `--model`, which
wins:

```sh
KATEGORY_LEAD_MODEL=<model> antigravity-kategory
```

- With a model you choose, the effort is `agy`'s default for it. Pass
  `--effort` to set it.
- Set the variable per command, do not export it. `opencode-kategory` reads it
  too and refuses a name with no slash. This launcher refuses one with a slash.

### Antigravity: when it refuses or stops

- **A project's agent has our name.** `agy` would run it instead of ours, with
  none of our hooks. So the launcher does not start. It names the file: rename
  or remove it.
- **A project's agent file cannot be read.** The launcher does not start either.
  Broken frontmatter, a doubled key, or a comment in `agents.json` or
  `plugins.json` is enough.
- **Our hooks do not run.** `agy` says nothing about that, so a supervisor
  watches for it. It stops `agy`, says why and starts it again, up to 3 times.
  Then it exits 97. Send your first message again after a restart, unless it was
  on the command line.
- **No restart** when the hooks had worked before in that run, when stdin is not
  a terminal, and in the headless and review flavors. It exits 97 at once.
- **A shell command exits 97** with `kategory: command not run`. No hook had
  answered yet in that conversation. Start `agy` again with its launcher.

### Antigravity: relay and wake

**Relay.** A lead at its context limit hands its run over. A new session then
starts by itself and takes the run on. Only `antigravity-kategory` has this, not
the headless and review flavors.

```text
the old lead hands its run over
 ↓
a new session starts in the background, in tmux
 ↓
did it take the run over, and is it still open?
 ↓ yes                    ↓ no
the old session ends      the new one is closed,
                          the old one stays
```

So two sessions never lead one run. To see the new session, use the command the
old one printed. It looks like this, and needs `tmux` on your `PATH`:

```sh
tmux -L antigravity-relay-<run>-<restart> attach
```

To leave it running, press `Ctrl-b`, then `d`.

- **The old session shows `program was interrupted`** when it ends. That is the
  relay. Do not use the resume command `agy` prints there: it opens the old
  conversation.
- **When it fails**, the old lead tells you, with the line to run in a fresh
  session: `/<role> resume <run>`. This can take up to about 19 minutes, as the
  launcher may start the new session several times.
- **The log:** `~/.antigravity-kategory/xdg-state/antigravity-relay/`, one
  `.log` file per handover.
- **The model:** `KATEGORY_LEAD_MODEL` is passed on. Options of your first
  session are not, `--model` among them.
- **macOS:** nothing to set up. A Mac that sleeps pauses the new session too.
- **Linux:** the new session can end when you log out everywhere. To keep it,
  run `loginctl enable-linger` once.

**Wake.** About half an hour after a lead ends its turn, a small program checks
its run. If nothing happened since, the lead gets a reminder and goes on. Text
you typed but did not send stays as it is. A lead that waits for your answer is
not woken, nor is one whose run is over.

To turn the wake off:

```sh
KATEGORY_WAKE=off antigravity-kategory
```

Only the exact value `off` does it. The relay has no switch. The headless and
review flavors never wake a lead.

To reach the lead, the harness saves `agy`'s local address and its token in
`xdg-state/kategory-antigravity/addresses/`. Only your user can read the file,
and agents are denied it. It is removed when `agy` ends or a relay fails.

### Antigravity: its folder

All of it is in `~/.antigravity-kategory`, which only you may read. The other
two flavors use `~/.antigravity-kategory-headless` and
`~/.antigravity-kategory-review`.

```text
~/.antigravity-kategory/
  <hash>/      one build of the harness
  state/       agy's own: login, settings,
               conversations, logs
  xdg-state/   the harness's run store
               and the relay's logs
```

- Your own `~/.gemini` is not used.
- The run store is `xdg-state/state/kernel-v2.db`. No other client shares it.
- The project's `CLAUDE.md` and `AGENTS.md` load, and so do its
  `.claude/rules`. Its own hooks and MCP servers do not.

**Remove an old build.** Each conversation keeps the build it started with, so
an update leaves the old one on disk. To free it:

1. Quit its sessions.
2. Delete its folder: `rm -r ~/.antigravity-kategory/<hash>`.
   `readlink ~/.antigravity-kategory/*/build` shows which build each folder
   holds.
3. Run `nix store gc`.

Do not resume a conversation of a deleted build: its hooks are gone. Never delete
`state/` or `xdg-state/` for this: they hold your login and your runs.

### Antigravity: what is missing

Against Claude Code:

- **A smaller lead context.** The lead is warned at 300k tokens and stopped at
  450k, not 600k.
- **No `/chief`.**
- **Role fields `agy` cannot honour.** A role's `tier` and `effort` have no
  effect, as it runs on its lead's model. Nor has `cache`. Of its `operations`
  only who may spawn whom is enforced. The rest is prose, as in Claude Code.
- **Missing tools.** No skill tool: an agent reads a skill by its path. No
  hand-back tool: a subagent's last text is its hand-back. No file search tool:
  it uses `rg`.
- **No profile with its own MCP servers or secret files.** Its build fails.
- **`sessionEnded` never fires.** `agy` has no event for it.

Limits of [relay and wake](#antigravity-relay-and-wake):

- **A lead that ran no shell command since `agy` started is not woken.** Its
  address is not known yet.
- **A turn you stop with Esc while a command runs is not woken.** `agy` tells no
  hook about it.
- **Another session in a run's worktree can be woken too**, though it does not
  lead the run. Claude Code has the same gap.
- **After `/clear`, the old conversation can still be woken** until you send the
  next message. You do not see it on screen.
- **After a failed relay the old lead is not woken** until it runs a shell
  command again. Else the reminder would send it into the next handover.
- **A supervisor that is killed hard leaves the address file behind.** Its token
  no longer works once `agy` has ended.

Limits of the launcher and its hooks:

- **With dead hooks a file edit can still run** before the supervisor stops
  `agy`. A shell command cannot.
- **The supervisor reads two undocumented files of `agy`**, its log and its
  transcript. If a version changes them, it can miss dead hooks and say
  nothing. Shell commands are still refused then.
- **A role as the session's own agent** (`--agent review-lead`) lacks the text a
  lead gets on top of its role.
- **A `/10x-engineer` run inside another** asks for an agent named `claude`,
  which `agy` has not. OpenCode has the same gap.
- **On Linux a `!command` typed before your first message is refused**: no hook
  has run yet.
- **A killed `agy` can leave shell commands running.** It is killed when it
  ignores a stop for 5 seconds.
- **Two starts at the same moment** can lose a key `agy` just wrote in
  `state/cache/onboarding.json`, where it notes which first-run screens you saw.
- **An `agy` command behind an option**, such as `--model x update`, is not
  refused.
- **`agy` can delete a file of your own Antigravity setup**,
  `~/.config/antigravity/credential-user-scope`, in some runs.
- **macOS: no CI.** Nothing runs the Antigravity checks there. `antigravity-e2e`,
  `antigravity-launcher` and `probe-antigravity-hooks` exist on Linux only. Run
  the other five that start the launcher or `agy` by hand:

  ```sh
  nix build --no-link \
    .#checks.aarch64-darwin.antigravity-launch \
    .#checks.aarch64-darwin.antigravity-validate \
    .#checks.aarch64-darwin.antigravity-hooks \
    .#checks.aarch64-darwin.antigravity-dead-hooks \
    .#checks.aarch64-darwin.antigravity-relay
  ```

  `antigravity-relay` covers the relay and the wake.
- **macOS: your own `!command` is not guarded.** It runs even when our hooks do
  not. An agent's command does not.
- **macOS: an agent's zsh reads no startup file of yours**, such as `~/.zshenv`.
  Aliases and variables set there are missing.

Not proven yet, as it takes a real login:

- **Phone control.** The launcher adds `--remote-control` when you are signed in
  and no `GEMINI_API_KEY` is set. It always adds `--no-server`, and the two were
  never tried together.
- **Signing in**, and how a real Gemini follows the harness.
- **A relay with a real Gemini.** It may not take the run over in time. Then the
  old session stays and shows the line to resume by hand. Phone control of the
  new session is unproven too.

## Disclaimer

> [!WARNING]
> - **Use at your own risk.** This is a personal, experimental setup, provided
>   "as is", with no warranty of any kind. See the [LICENSE](../LICENSE).
> - **No liability.** The authors are not liable for any damage, data loss,
>   leaked data, costs or other harm from using it.
> - **It can leak your data.** The agents read files, run commands and use
>   the network on your machine. What they read can be sent to the model's
>   provider (Anthropic, Google or the one you set in OpenCode), to GitHub and
>   to any MCP server you add.
> - **Not security-audited.** The guards are best effort and can miss
>   things. Do not run it on machines or repositories holding secrets or data
>   you cannot afford to expose.
> - **It stores data locally.**
>   - The `state` program keeps run logs, questions, answers, decisions and
>     state in a local SQLite database, `~/.local/state/state/kernel-v2.db`
>     (`$XDG_STATE_HOME/state/kernel-v2.db` when set). An older `kernel.db`
>     beside it stays as it was: `state` no longer opens it.
>   - Claude Code keeps your login, transcripts, settings and MCP servers in
>     `~/.claude-kategory`.
>   - Antigravity keeps your login, transcripts and settings in
>     `~/.antigravity-kategory`, with a run store of its own.
>   - Helper files go in `/tmp`, `~/.10x` and git worktrees inside your
>     repositories.
>
> By running it you accept these terms.
