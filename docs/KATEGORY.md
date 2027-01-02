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

## Install

You need Nix 2.30 or newer. No Nix yet? Install it with the
[Determinate Nix installer](https://docs.determinate.systems/), then open a
new terminal:

```sh
curl --proto '=https' --tlsv1.2 -sSf -L https://install.determinate.systems/nix | sh -s -- install
```

Nix says a feature is disabled, here or later? Add
`--extra-experimental-features "nix-command flakes"` to that command.

You installed `claude-kategory` or `claude-kategory-rc` before? Remove both first,
as Nix refuses two packages with the same program. A name you do not have does no
harm. Servers that run stay up, on the old version until you restart them:

```sh
nix profile remove claude-kategory claude-kategory-rc
```

Now install everything and log in:

```sh
nix profile add "github:Ivy-Apps/kategory" \
  --extra-experimental-features "nix-command flakes"
claude-kategory auth login   # Claude
gh auth login                # GitHub, so the agents can open pull requests
```

On a Mac the first install compiles for some minutes. You get:

| Program | What it is |
|---|---|
| `claude-kategory` | Claude Code with the harness |
| `kategory-factory` | Serves your repositories, a chief and an admin to your phone |
| `claude-kategory-rc` | Serves one repository to your phone |
| `herdr` | HERDR, the terminal app the agents open their tabs in |
| `gh` | GitHub's command line. A login you already have is kept |

- **Older Nix:** write `nix profile install` for `nix profile add`. Before 2.20
  `kategory-factory update` does not work.
- **Nix stops at a `gh` or `herdr` you installed with it before:** remove that
  one, such as `nix profile remove gh`. Then install again. The command Nix
  itself suggests may name the wrong package.

## Update

In a HERDR tab:

```sh
kategory-factory update
```

It gets the new version and restarts your servers. Which ones it leaves:
[Update the factory](#update-the-factory). You serve nothing to your phone? This
is enough, in any terminal:

```sh
nix profile upgrade --refresh kategory
```

`--refresh` makes Nix check GitHub again. Without it an older Nix may stay on a
cached copy for up to an hour.

## Use it

- **One task, at the computer.** Start it in your project, a git repository:

  ```sh
  claude-kategory
  ```

  Then give `/engineer` the task:

  ```text
  /engineer <task: what you want changed>
  ```

  It researches, asks you each decision as a question, builds the change
  through subagents, reviews it and hands back a pull request with green CI.

- **Many repositories, from your phone.** See
  [The factory](#the-factory-work-from-your-phone).

<details>
<summary>Try it without an install, or install single parts</summary>

Try it from your project:

```sh
nix run "github:Ivy-Apps/kategory#claude-kategory"
```

Keep the quotes: zsh, the macOS shell, can read `#` as a special character. The
parts are `claude-kategory`, `claude-kategory-rc` and `kategory-factory`.

| You want | Run |
|---|---|
| Try a part | `nix run "github:Ivy-Apps/kategory#<part>"` |
| Try its latest version | `nix run --refresh "github:Ivy-Apps/kategory#<part>"` |
| Install a part | `nix profile add "github:Ivy-Apps/kategory#<part>"` |
| Update a part | `nix profile upgrade --refresh <part>` |
| Remove a part | `nix profile remove <part>` |
| Remove the whole install | `nix profile remove kategory` |

- Install all or single parts, never both.
- A single part brings no HERDR and no `gh`. Install those yourself.

</details>

## What you get

The skills to run, `/engineer` first:
[Where to start](harness/README.md#where-to-start).

Push notifications come through [the factory](#the-factory-work-from-your-phone).
PR-activity wake-ups work only on the author's own server.

### Headless `claude -p`

After each turn a sleeper waits about 30 minutes, then nudges a stalled
lead. It is on by default. In a headless `claude -p` run it keeps the
process open after the last answer, until the sleep ends. Turn it off for
such a run:

```sh
KATEGORY_WAKE=off claude-kategory -p "<prompt>"
```

Only the exact value `off` turns it off.

## The factory: work from your phone

`kategory-factory` turns your Mac or Linux computer into a factory. You drive it
from the Claude app on your phone. It opens one HERDR tab per repository, one for
chief and one for admin. Each tab runs a server your phone can reach.

> [!WARNING]
> - **Agents run as you.** They can use your files, your keys and your logins.
> - **Start only repositories you trust.** `start` answers Claude Code's trust
>   question for you.

### Set it up

Do the [install](#install) and both logins first. A claude.ai login is a must: an
API key or a provider such as Bedrock does not work. Then open HERDR:

```sh
herdr
```

In one of its tabs, name the repositories to serve:

```sh
kategory-factory start ~/code/my-app ~/code/my-site
```

Each server is named after its folder in the Claude app:

| On your phone | What to ask |
|---|---|
| A repository, such as `my-app` | Open a new chat and give it work. It gets its own git worktree. The chat that is there already works in the folder itself |
| `chief` | "start an agent for issue 12", "merge 12". It runs many agents for you |
| `admin` | "status", "start my-site", "restart my-app", "update" |

Chief's agents show on your phone too, not as HERDR tabs. Chief merges a pull
request when you say so, or by itself in its autonomous mode. GitHub decides what
can be merged, so protect your main branch there.

### The commands

Run them in a tab of the terminal HERDR app. Only `add` works anywhere. A folder
is a path, as for `cd`.

| You run | It does |
|---|---|
| `kategory-factory start <folder>...` | Serves these, chief and admin. What runs already stays. It remembers the list |
| `kategory-factory start` | Serves the remembered list again. The first time only chief and admin |
| `kategory-factory stop <folder>...` | Ends their servers and agents, and takes them off the list. Chief's agents run on |
| `kategory-factory stop` | Ends everything, chief's agents too. The list stays |
| `kategory-factory restart [<folder>...]` | Ends the servers and starts them again. With no folder: all of them |
| `kategory-factory status` | Prints each server, its path, whether it runs, and the free disk space. On a Mac it warns about battery power and automatic updates |
| `kategory-factory add <url>` | Clones a repository into the folder you are in. `start` it next |
| `kategory-factory update` | Gets the new version, then restarts the servers |

- **When no repository is served,** the folders you name replace the list.
- **`stop` never asks,** even when agents are at work.
- **Your own way in stays.** No command ends the server of the folder you run it
  in. To reach all of them, run it in a folder you do not serve.
- **An agent you started by hand** without remote control is left alone.

### Before you leave

- **Lid open, charger in.** A closed laptop may sleep, and then your phone cannot
  reach it.
- **Lock the screen.** Let the display sleep. The agents work on.
- **Turn off automatic macOS updates.** One may restart the Mac, which ends all
  servers. System Settings, General, Software Update, Automatic Updates: turn
  off "Install macOS updates". Check it yourself: `status` says nothing
  if this was never set.
- **Run `kategory-factory status`.** All you need says `runs`. Open one chat from
  your phone.
- **Optional, on a Mac:** `sudo pmset -c sleep 0` keeps it awake on the charger
  even while no server runs.

The servers keep the computer awake. A Linux computer may not allow it: the
server's tab then says so.

### When something stops

- **The network drops:** each server starts again by itself, 30 seconds after it
  stopped, until it works. After a long outage old chats may not come back. Open a
  new one.
- **The computer or HERDR restarts:** open HERDR and run `kategory-factory start`.
- **A server does not come up:** `start` names it. Its tab may say why.

### Update the factory

`kategory-factory update` restarts all servers but admin's and the one of the
folder you run it in. They stay on the old version, so you keep a way in.

- **Admin's turn:** at the computer, run
  `kategory-factory restart ~/.kategory-factory/admin`.
- **Agents in a tab of their own, and chief's,** stay on the old version until
  they end. The command names them. Update when few are at work.
- **You upgraded by hand before:** `update` finds nothing newer and restarts
  nothing. Run `kategory-factory restart --spare-admin`.
- **You installed it in your NixOS or Home Manager configuration:** `update`
  cannot change that. Update the kategory input there, apply it, then run
  `kategory-factory restart --spare-admin`.

## Serve one repository: claude-kategory-rc

The factory runs this program in each tab. Run it yourself to serve one
repository without chief and admin. In a HERDR tab, from your project:

```sh
claude-kategory-rc
```

The server opens the first agent itself, in the folder you start it in. Each
agent you start later from your phone gets its own git worktree.

It needs HERDR, a git repository and a claude.ai login. If one is missing, it
stops and says which.

> [!WARNING]
> - An agent you use from your phone acts as you, as in the factory. Starting
>   the server trusts the repository.
> - Agents start in `auto` permission mode. Pass another one with
>   `--permission-mode`.
> - The first agent works in your folder itself. It can change uncommitted work
>   there. Pass `--no-create-session-in-dir` to start without it.

Good to know, in the factory too:

- **In HERDR:** a phone agent shows there only after its first relay. The next
  agent then opens in a new tab, and you can reach it from your phone too.
- **Old chats:** the old chat may stay open on your phone after a relay. Go on in
  the new one.
- **More options:** other arguments go to the server, such as `--name` and
  `--capacity`. `--spawn` is `worktree` unless you pass another. Do not pass
  `--continue` or `--session-id`: they clash with it.
- **After a stop:** the server starts again by itself after 30 seconds. You ended
  it? Start it again in the same folder within about 4 hours, and your
  [sessions come back](https://code.claude.com/docs/en/remote-control#resume-sessions-after-stopping-the-server).
  They do not if you started it with `--no-create-session-in-dir`, or ran a
  second server in that folder.
- **Stop:** Ctrl-C ends the server. Agents that a relay opened in HERDR tabs run
  on.
- **Sleep:** only a server keeps the computer awake. A relayed agent alone does
  not.

## Relay: the next agent opens in a new tab of terminal or desktop HERDR

An agent that runs out of context hands its task over to a fresh one. In
HERDR, the terminal app or the desktop app, the next agent opens by itself. The
[install](#install) brings the terminal app.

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

## Disclaimer

> [!WARNING]
> - **Use at your own risk.** This is a personal, experimental setup, provided
>   "as is", with no warranty of any kind. See the [LICENSE](../LICENSE).
> - **No liability.** The authors are not liable for any damage, data loss,
>   leaked data, costs or other harm from using it.
> - **It can leak your data.** The agents read files, run commands and use
>   the network on your machine. What they read can be sent to Anthropic, to
>   GitHub and to any MCP server you add.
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
>   - Helper files go in `/tmp`, `~/.10x` and git worktrees inside your
>     repositories.
>
> By running it you accept these terms.
