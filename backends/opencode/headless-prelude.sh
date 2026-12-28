# shellcheck shell=bash disable=SC2154,SC2312 # default.nix sets the inputs, and a masked failure fails the assertion around it
# The setup checks.opencode-headless's phases, checks.probe-opencode-hooks and
# the captures of captures.nix share, sourced by each: a fresh HOME under the
# working dir, the scripted model ($scripted_model) on loopback in place of
# DeepSeek's API, and `scripted_run`, which runs a kategory against it with a
# tap on its hook adapter.

# Every file below lives in the dir the phase started in, $work: a phase
# runs OpenCode in a project dir under it.
work=$PWD
export HOME=$work/home
mkdir -p "$HOME"

fail() {
  echo "opencode-headless-check: $*" >&2
  exit 1
}

lead_model=scripted-lead
worker_model=scripted-worker

# Starts the scripted model on script file $1 (see scripted-model.py), its
# requests logged to $work/requests and its captures written under
# $work/captures, and waits for its port.
start_model() {
  touch "$work/requests"
  mkdir -p "$work/captures"
  python3 -I "$scripted_model" "$work/port" "$work/requests" "$1" "$work/captures" &
  model=$!
  trap 'kill "$model" 2>/dev/null || true' EXIT
  for _ in $(seq 100); do
    [ ! -s "$work/port" ] || break
    sleep 0.1
  done
  [ -s "$work/port" ] || fail "the scripted model did not start"
}

# A tap on the adapter, which runs each hook with subprocess.run: it records
# every command and the event on its stdin to $work/hooks.tap. Its
# sitecustomize shadows the interpreter's own, which this adapter does not
# need.
mkdir "$work/tap"
cat >"$work/tap/sitecustomize.py" <<'EOF'
import json
import os
import subprocess

run = subprocess.run


def tapped(args, *rest, **kwargs):
    # Bytes, as ctx sends git, are no hook's event.
    given = kwargs.get("input")
    event = given if isinstance(given, str) else None
    with open(os.environ["HOOK_TAP"], "a") as tap:
        tap.write(json.dumps({"command": args, "input": event}) + "\n")
    return run(args, *rest, **kwargs)


subprocess.run = tapped
EOF
touch "$work/hooks.tap"

# Runs kategory $1 to its end, `run --auto` with the rest of the args, against the
# started model: the built-in deepseek provider pointed at it, with its two
# models, the lead on the first and every other agent on the second. No
# models.dev fetch: the build has no network. Its output lands in $work/run.out
# and run.err; it fails the check on a non-zero exit. The variables set before
# the call reach the run. The limit only stops a hung run: it leaves
# room for the longest, the captures' lead that spawns every role.
scripted_run() {
  local kategory=$1 status=0
  shift
  # </dev/null is load-bearing: when stdin is not a TTY, `run` reads it to EOF
  # for a piped message, so an open pipe stalls it after "init" forever.
  with_scripted_model timeout 600 "$kategory" run --auto "$@" </dev/null >"$work/run.out" 2>"$work/run.err" || status=$?
  [ "$status" = 0 ] || fail "run exited $status: $(tail -c 2000 "$work/run.out" "$work/run.err")"
}

# Runs command $@ with the env a kategory needs to reach the started model
# and to tap its hook adapter, as `scripted_run` says.
with_scripted_model() {
  local provider
  # A context of 1M, as DeepSeek's: a turn past 300k for the context guard
  # does not set off OpenCode's compaction.
  provider=$(jq -cn --arg url "http://127.0.0.1:$(cat "$work/port")/v1" --arg lead "$lead_model" --arg worker "$worker_model" \
    '{limit: {context: 1000000, output: 32000}} as $model
    | {provider: {deepseek: {options: {baseURL: $url}, models: {($lead): $model, ($worker): $model}}}}')
  OPENCODE_CONFIG_CONTENT=$provider DEEPSEEK_API_KEY=dummy OPENCODE_DISABLE_MODELS_FETCH=1 \
    KATEGORY_LEAD_MODEL=deepseek/$lead_model KATEGORY_WORKER_MODEL=deepseek/$worker_model \
    PYTHONPATH=$work/tap HOOK_TAP=$work/hooks.tap \
    "$@"
}

# Captures what each session of kategory $kategory receives, under
# $work/captures: probe-hooks.py ($probe) plans the $names captures.nix sets,
# one run each, then checks that none is lost.
capture_sessions() {
  local session args
  git init -q --initial-branch=main "$HOME/project"
  cd "$HOME/project" || exit
  python3 -I "$probe" capture-plan "$flavor" "$names" "$lead_model" "$worker_model" >"$work/plan.json"
  start_model "$work/plan.json"
  while IFS= read -r session; do
    readarray -t args < <(jq -r '.[]' <<<"$session")
    scripted_run "$kategory" "${args[@]}"
  done < <(jq -c '.sessions[]' "$work/plan.json")
  python3 -I "$probe" capture-check "$work/plan.json" "$work/captures"
}

# harness-dry-run's review world, small: the fake gh serves PR #1 of
# owner/toy, $pr_url, from $work/gh, its repo the bare $work/origin.git
# beside it, and the review runs in $work/repo, a clone checked out at the
# PR's head. Its diff, hello.txt from hello to bye, is docs-only.
repo_url=https://github.com/owner/toy
pr_url=$repo_url/pull/1
review_world() {
  export GH_REPO=owner/toy HARNESS_DRY_RUN_GH_STATE=$work/gh
  git config --global user.name headless-check
  git config --global user.email headless-check@example.invalid
  git config --global "url.$work/origin.git.insteadOf" "$repo_url"
  git init -q --bare --initial-branch=main "$work/origin.git"
  git init -q --initial-branch=main "$work/src"
  echo hello >"$work/src/hello.txt"
  git -C "$work/src" add hello.txt
  git -C "$work/src" commit -q -m base
  git -C "$work/src" checkout -q -b say-bye
  echo bye >"$work/src/hello.txt"
  git -C "$work/src" commit -q -a -m "Say bye"
  git -C "$work/src" push -q "$work/origin.git" main say-bye say-bye:refs/pull/1/head
  mkdir -p "$work/gh/prs"
  jq -n --arg url "$pr_url" '{number: 1, url: $url, title: "Say bye", body: "hello.txt says bye.",
    baseRefName: "main", headRefName: "say-bye", state: "OPEN", isDraft: false,
    comments: [], reviews: [], commits: []}' >"$work/gh/prs/1.json"
  git clone -q "$repo_url" "$work/repo"
  git -C "$work/repo" checkout -q --detach origin/say-bye
}

# A scripted turn: a shell call of command $1.
shell_turn() {
  jq -cn --arg command "$1" '{tool: "shell", args: {command: $command, description: "the scripted step"}}'
}

# A scripted turn: a spawner call ($spawner) that starts agents $1, a JSON list.
spawn_turn() {
  jq -cn --arg spawner "$spawner" --argjson agents "$1" '{tool: $spawner, args: {agents: $agents}}'
}

# The run store of the review flavor: its wrapper moves XDG_STATE_HOME here.
review_store=$HOME/.opencode-kategory-review/state

# The report pr-review.yml reads of the review world's PR, from that store.
review_report() {
  XDG_STATE_HOME=$review_store "$state" report review --pr "$pr_url" --json
}

# The events the adapter sent the kernel's hook $1, `state-hook <hook>`.
kernel_events() {
  jq -c --arg hook "$1" \
    'select((.command[0] | endswith("/state-hook")) and .command[1] == $hook) | .input | fromjson' "$work/hooks.tap"
}
