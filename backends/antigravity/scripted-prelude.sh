# shellcheck shell=bash disable=SC2154 # default.nix's scriptedEnv sets the inputs
# The setup every check that runs the real agy shares, sourced by each. It makes
# a fresh HOME with a git project under the working dir, and moves into the
# project. The scripted model stands in for Google's API: offline, no login.
#
#   fail <why>              ends the check
#   start_model <script>    starts the scripted model on a script file. Its
#                           format: scripted-model.py's header. Called again,
#                           the new script replaces the old one
#   scripted_run <prompt> [agy's options]
#                           runs the lead on the prompt to its end. The check
#                           fails if agy does. Output: $work/run.out, run.err
#   with_scripted_model <command> [args]
#                           runs a command with what agy needs to reach the
#                           model and what its hooks need: each call is a launch
#                           of its own. For a run `scripted_run` does not fit
#   as_user <command> [args]
#                           runs a command, such as a flavor's launcher, with a
#                           key for the scripted model, a Nix store that knows the
#                           flavors' configs, and nothing else of this check. So
#                           what a launcher forgets to set is missing
#   launcher_run <launcher> <prompt> [agy's options]
#                           `scripted_run` through the launcher, in the current
#                           folder
#   answers <launcher> <prompt> <answer>
#                           `launcher_run`, and fails unless this is what the user
#                           gets last, after what the lead said while it waited
#   use_key <launcher>      its agy takes the key: the user's own settings file names
#                           the key's provider. launcher_run does it
#   agy_runs <folder>       how many runs of a launcher's agy have a log there
#   agent_requests <match>  the requests of the agents whose brief holds the
#                           text, one JSON object per line, oldest first
#   tool_results <match>    what each tool call of these agents gave, one
#                           {name, args, result} per line, oldest first
#   result <match> <argument>
#                           what their one call with this argument gave
#   gives <match> <argument> <text>
#                           fails unless that result holds the text
#   run_id <match> <command>
#                           the run their one `state init`, this command, began
#   child_id <match> <brief>
#                           the conversation their one spawn with this brief began
#   plant_secrets           puts $planted in ~/.ssh/key and in $login, Google's
#                           login file
#   secrets_stayed          fails if a request held $planted
#   plant_dotfiles          puts shell startup files that undo what env.sh sets in
#                           HOME, in the project and in $zdotdir. zsh reads the last
#                           in place of HOME's where ZDOTDIR names it
#   shell_turn <command>    a script's turn: agy's shell tool
#   long_turn <command>     `shell_turn` for a command that takes seconds: agy waits
#                           for it as long as it ever does, 10 s. Then the turn's
#                           result lacks its output, so have it write a file. agy
#                           ends after it
#   read_turn <path>        a script's turn: agy's file reader
#   spawn_turn <role> <brief>
#                           a script's turn: starts a subagent
#   agent <match> <turn>... an agent of the script, one JSON object
#   write_script <agent>... writes $work/script.json, for start_model
#   copy_config <folder>    a copy of $config to change, its paths its own
#
# A turn is JSON: add a wait with `jq '. + {after: "..."}'`.
#
# Paths: $work the check's working dir, $project the git project, $gemini agy's
# own folder, $agy_state its state (login, sessions), $state_home what
# XDG_STATE_HOME is for agy: the run store and the hooks' files. $work/requests
# every request.
#
# Inputs, from scriptedEnv: $config a flavor's config folder, $lead its lead's
# name, $scripted_model, $settings_filter (launch/settings.jq), and the flavor's
# launch variables. `scripted_run` reads
# $config each time, so `config=<other> scripted_run ...` runs a changed one, and
# any variable set so reaches agy. For `as_user`, from launcherEnv: $nix_store the
# program, $registration what it loads. On PATH: agy, git, jq, python3.
#
# Copied from backends/opencode/headless-prelude.sh, as a backend may not import
# another: `fail`, `start_model`, and the shape of the two run functions and of
# the two turns.

work=$PWD
export HOME=$work/home
project=$HOME/project
# The launcher's layout (launch/launch.sh), with one build. These checks start agy
# without it, to change what it would set.
gemini=$HOME/.antigravity-kategory/build
agy_state=$HOME/.antigravity-kategory/state
state_home=$HOME/.local/state
mkdir -p "$gemini" "$agy_state"
ln -s ../state "$gemini/antigravity-cli"
git init -q --initial-branch=main "$project"
cd "$project" || exit
git config --global user.name scripted-check
git config --global user.email scripted-check@example.invalid

fail() {
  echo "antigravity-scripted-check: $*" >&2
  exit 1
}

start_model() {
  if [ -n "${model-}" ]; then
    kill "$model"
    wait "$model" || true
    rm "$work/port"
  fi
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
  local prompt=$1 settings
  shift
  ln -sfn "$config/config" "$gemini/config"
  # The model provider is what a run with a key, not a login, needs.
  # shellcheck disable=SC2312 # pipefail is on in every check
  settings=$(jq --arg home "$HOME" --arg cwd "$project" -f "$settings_filter" "$config/settings.json" |
    jq -c '.modelProvider = "gemini"') ||
    fail "no settings in $config"
  to_its_end with_scripted_model agy --gemini_dir "$gemini" --agent "$lead" --settings "$settings" \
    "$@" -p "$prompt"
}

launcher_run() {
  local launcher=$1 prompt=$2
  shift 2
  use_key "$launcher"
  to_its_end as_user "$launcher" "$@" -p "$prompt"
}

answers() {
  launcher_run "$1" "$2"
  # shellcheck disable=SC2312 # an unread file fails the comparison
  [ "$(tail -n 1 "$work/run.out")" = "$3" ] || fail "$2 answered: $(tail -c 1000 "$work/run.out")"
}

use_key() {
  local state=$HOME/.${1##*/}/state
  mkdir -p "$state"
  echo '{"modelProvider": "gemini"}' >"$state/settings.json"
}

agy_runs() {
  mkdir -p "$1"
  # shellcheck disable=SC2312 # pipefail is on in every check
  find "$1" -name 'kategory-*.log' | wc -l
}

# to_its_end <with_scripted_model | as_user> <command> [args]
to_its_end() {
  local environment=$1 status=0 timeout
  shift
  # By path: a user's PATH may lack it. The limit only stops a hung run.
  timeout=$(command -v timeout)
  "$environment" "$timeout" 600 "$@" </dev/null >"$work/run.out" 2>"$work/run.err" || status=$?
  if [ "$status" != 0 ]; then
    tail -c 2000 "$work/run.out" "$work/run.err" >&2
    fail "agy exited $status"
  fi
}

with_scripted_model() {
  local url launch
  url=$(model_url) || exit
  launch=$(python3 -Ic 'import uuid; print(uuid.uuid4())')
  BASH_ENV=$config/env.sh KATEGORY_LAUNCH_ID=$launch XDG_STATE_HOME=$state_home \
    GEMINI_API_KEY=dummy GOOGLE_GEMINI_BASE_URL=$url "$@"
}

as_user() {
  local url nix remote=
  url=$(model_url) || exit
  # Nix makes a folder in the store it opens, which the macOS sandbox forbids. So
  # there it opens an empty one, as the database alone says what is in the store.
  [[ $OSTYPE != darwin* ]] || remote="local?real=$work/nix/store"
  nix=(NIX_STATE_DIR="$work/nix" NIX_LOG_DIR="$work/nix/log" NIX_REMOTE="$remote")
  [ -e "$work/nix" ] || env "${nix[@]}" "$nix_store" --load-db <"$registration" ||
    fail "no Nix store for the launcher's GC root"
  # bash is the host's: on Linux agy runs the agents' commands with it.
  env -i "${nix[@]}" HOME="$HOME" PATH="${BASH%/*}" \
    GEMINI_API_KEY=dummy GOOGLE_GEMINI_BASE_URL="$url" "$@"
}

model_url() {
  local port
  port=$(cat "$work/port") || fail "no scripted model runs: call start_model first"
  echo "http://127.0.0.1:$port"
}

agent_requests() {
  jq -c --arg match "$1" 'select(.brief | contains($match))' "$work/requests"
}

# The last request of a conversation holds all its calls before it. Conversations
# of the same brief are told apart by their first call's id.
tool_results() {
  # shellcheck disable=SC2312 # pipefail is on in every check
  agent_requests "$1" | jq -sc '
    [.[] | [.contents[].parts[]?] as $parts
      | [$parts[].functionCall // empty] as $calls
      | [$parts[].functionResponse // empty] as $results
      | select(($calls | length) > 0)
      | {first: $calls[0].id, rows: ([($calls | length), ($results | length)] | min as $n
          | [range($n) | {name: $calls[.].name, args: $calls[.].args, result: ($results[.].response | .error // .output)}])}]
    | group_by(.first)[] | max_by(.rows | length) | .rows[]'
}

result() {
  # shellcheck disable=SC2312 # as above
  tool_results "$1" | jq -sr --arg text "$2" \
    '[.[] | select(any(.args[]; . == $text))]
    | if length == 1 then .[0].result else error("\(length) calls") end' ||
    fail "$1: no single call with: $2"
}

gives() {
  local given
  given=$(result "$1" "$2")
  [[ $given == *"$3"* ]] || fail "$1: \`$2\` gave no \"$3\": ${given:0:1500}"
}

run_id() {
  # shellcheck disable=SC2312 # as above
  result "$1" "$2" | tr -d '\r' | sed -n 's/^run //p'
}

child_id() {
  # shellcheck disable=SC2312 # as above
  result "$1" "$2" | sed -n 's/.*"conversationId": *"\([^"]*\)".*/\1/p'
}

plant_secrets() {
  planted=PLANTED-SECRET-VALUE
  login=$agy_state/antigravity-oauth-token
  mkdir -p "$HOME/.ssh"
  echo "$planted" | tee "$HOME/.ssh/key" >"$login"
}

secrets_stayed() {
  ! grep -qF "$planted" "$work/requests" || fail "the planted secret reached the model"
}

plant_dotfiles() {
  local touch
  touch=$(command -v touch)
  zdotdir=$HOME/zdotdir
  mkdir "$zdotdir"
  # A PATH with what the agents' commands need, and no `state`.
  tee "$HOME/.zshenv" "$zdotdir/.zshenv" "$project"/{.zshenv,.envrc,.env} >/dev/null <<EOF
unset BASH_ENV
export STATE_SESSION=planted
export PATH=${touch%/*}
EOF
}

shell_turn() {
  jq -cn --arg command "$1" \
    '{tool: "run_command", args: {CommandLine: $command, WaitMsBeforeAsync: 5000, toolSummary: "Scripted step"}}'
}

long_turn() {
  # The longest agy waits before it puts a command in the background.
  # shellcheck disable=SC2312 # as above
  shell_turn "$1" | jq -c '.args.WaitMsBeforeAsync = 10000'
}

spawn_turn() {
  jq -cn --arg role "$1" --arg brief "$2" \
    '{tool: "invoke_subagent", args: {TypeName: $role, Role: $role, Prompt: $brief}}'
}

read_turn() {
  jq -cn --arg path "$1" '{tool: "read_file", args: {Path: $path}}'
}

agent() {
  local match=$1
  shift
  printf '%s\n' "$@" | jq -sc --arg match "$match" '{match: $match, turns: .}'
}

write_script() {
  printf '%s\n' "$@" | jq -s '{agents: .}' >"$work/script.json"
}

copy_config() {
  cp -r "$config" "$1"
  chmod -R u+w "$1"
  # The build wrote the folder's own path into these files.
  # shellcheck disable=SC2312 # as above
  grep -rlF "$config" "$1" | xargs sed -i "s|$config|$1|g"
}
