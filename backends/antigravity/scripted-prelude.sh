# shellcheck shell=bash disable=SC2154 # default.nix's scriptedEnv sets the inputs
# The setup every check that runs the real agy shares, sourced by each. It makes
# a fresh HOME with a git project under the working dir, and moves into the
# project. The scripted model stands in for Google's API: offline, no login.
#
#   fail <why>              ends the check
#   start_model <script>    starts the scripted model on a script file. Its
#                           format: scripted-model.py's header. Once per check
#   scripted_run <prompt> [agy's options]
#                           runs the lead on the prompt to its end. The check
#                           fails if agy does. Output: $work/run.out, run.err
#   with_scripted_model <command> [args]
#                           runs a command with what agy needs to reach the
#                           model, for a run that `scripted_run` does not fit
#   agent_requests <match>  the requests of the agents whose brief holds the
#                           text, one JSON object per line, oldest first
#   shell_turn <command>    a script's turn: agy's shell tool
#   spawn_turn <role> <brief>
#                           a script's turn: starts a subagent
#
# A turn is JSON: add a wait with `jq '. + {after: "..."}'`.
#
# Paths: $work the check's working dir, $project the git project, $gemini agy's
# own folder, $agy_state its state (login, sessions), $work/requests every
# request.
#
# Inputs, from scriptedEnv: $config a flavor's config folder, $lead its lead's
# name, $scripted_model, and the flavor's launch variables. `scripted_run` reads
# $config each time, so `config=<other> scripted_run ...` runs a changed one, and
# any variable set so reaches agy. On PATH: agy, git, jq, python3.
#
# Copied from backends/opencode/headless-prelude.sh, as a backend may not import
# another: `fail`, `start_model`, and the shape of the two run functions and of
# the two turns.

work=$PWD
export HOME=$work/home
project=$HOME/project
# The launcher's layout: the config per build, the state beside it.
gemini=$HOME/.antigravity-kategory/build
agy_state=$HOME/.antigravity-kategory/state
mkdir -p "$gemini" "$agy_state"
ln -s ../state "$gemini/antigravity-cli"
git init -q --initial-branch=main "$project"
cd "$project" || exit

fail() {
  echo "antigravity-scripted-check: $*" >&2
  exit 1
}

start_model() {
  touch "$work/requests"
  python3 -I "$scripted_model" "$work/port" "$work/requests" "$1" &
  model=$!
  trap 'kill "$model" 2>/dev/null || true' EXIT
  for _ in $(seq 100); do
    [ ! -s "$work/port" ] || break
    sleep 0.1
  done
  [ -s "$work/port" ] || fail "the scripted model did not start"
}

scripted_run() {
  local prompt=$1 settings status=0
  shift
  ln -sfn "$config/config" "$gemini/config"
  # The model provider is what a run with a key, not a login, needs.
  settings=$(jq -c --arg home "$HOME" --arg project "$project" \
    '.modelProvider = "gemini" | .trustedWorkspaces = [$project]
    | .permissions.deny |= map(sub("@HOME@"; $home))' "$config/settings.json") ||
    fail "no settings in $config"
  # The limit only stops a hung run.
  with_scripted_model timeout 600 agy --gemini_dir "$gemini" --agent "$lead" --settings "$settings" \
    "$@" -p "$prompt" </dev/null >"$work/run.out" 2>"$work/run.err" || status=$?
  if [ "$status" != 0 ]; then
    tail -c 2000 "$work/run.out" "$work/run.err" >&2
    fail "agy exited $status"
  fi
}

with_scripted_model() {
  local port
  port=$(cat "$work/port") || fail "no scripted model runs: call start_model first"
  GEMINI_API_KEY=dummy GOOGLE_GEMINI_BASE_URL=http://127.0.0.1:$port "$@"
}

agent_requests() {
  jq -c --arg match "$1" 'select(.brief | contains($match))' "$work/requests"
}

shell_turn() {
  jq -cn --arg command "$1" \
    '{tool: "run_command", args: {CommandLine: $command, WaitMsBeforeAsync: 5000, toolSummary: "Scripted step"}}'
}

spawn_turn() {
  jq -cn --arg role "$1" --arg brief "$2" \
    '{tool: "invoke_subagent", args: {TypeName: $role, Role: $role, Prompt: $brief}}'
}
