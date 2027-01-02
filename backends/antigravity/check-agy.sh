# shellcheck shell=bash
# checks.antigravity-validate: agy on one built config folder, offline.
#
# Usage: check-agy.sh <config folder> <lead's name> <skills> <agents> <settings filter>
# <skills> and <agents> are how many of each agy must find. The filter is the
# launcher's, launch/settings.jq.
set -euo pipefail
folder=$1 lead=$2 skills=$3 agents=$4 settings_filter=$5

work=$(mktemp -d)
export HOME=$work/home AGY_CLI_DISABLE_AUTO_UPDATE=1
mkdir "$HOME"

fail() {
  echo "ERROR: $folder: $1" >&2
  exit 1
}

# validate <plugin> <skills> <agents> <hooks>: prints `ok` where agy has no
# complaint and finds them all, else its report. It skips an agent file it cannot
# read, so the numbers count.
validate() {
  local report status=0
  report=$(agy plugin validate --strict --json "$1" 2>/dev/null) || status=$?
  jq -r --argjson status "$status" --argjson skills "$2" --argjson agents "$3" \
    --argjson hooks "$4" \
    'if $status == 0 and .components.skills == $skills and .components.agents == $agents
       and .components.hooks == $hooks
     then "ok" else . end' <<<"$report"
}

# start <folder>: runs its lead with a model that does not answer. Prints `started`
# once agy's log names a request to the model, as it makes none before the lead is up.
# Else agy's exit code: 3 on a tool it does not know, which `validate` accepts, 1 on
# an unknown agent, 124 when the time is up. Only a hung agy takes that long.
start() {
  local gemini settings run status=0
  gemini=$(mktemp -d "$work/gemini.XXXX")
  ln -s "$1/config" "$gemini/config"
  # The model provider is what a run with a key, not a login, needs.
  # shellcheck disable=SC2312 # pipefail is on
  settings=$(jq --arg home "$HOME" --arg cwd "$PWD" -f "$settings_filter" "$1/settings.json" |
    jq -c '.modelProvider = "gemini"')
  GEMINI_API_KEY=none GOOGLE_GEMINI_BASE_URL=http://127.0.0.1:9 \
    timeout 300 agy --gemini_dir "$gemini" --agent "$lead" --settings "$settings" \
    --log-file "$gemini/log" -p hello </dev/null >"$work/log" 2>&1 &
  run=$!
  until grep -qsF ":streamGenerateContent" "$gemini/log"; do
    if ! kill -0 "$run" 2>/dev/null; then
      wait "$run" || status=$?
      echo "$status"
      return
    fi
    sleep 0.1
  done
  kill "$run"
  wait "$run" || true
  echo started
}

report=$(validate "$folder/kit" "$skills" 0 1)
[ "$report" = ok ] || fail "agy finds a fault in the skills or the prompt hook: $report"
report=$(validate "$folder/kit/roles" 0 "$agents" 0)
[ "$report" = ok ] || fail "agy finds a fault in the agents: $report"
status=$(start "$folder")
if [ "$status" != started ]; then
  cat "$work/log" >&2
  fail "the lead does not start: exit code $status"
fi

# The same three on planted faults, so none passes for a reason of its own.
planted=$work/planted
cp -r "$folder" "$planted"
chmod -R u+w "$planted"
# The build wrote the folder's own path into these files.
# shellcheck disable=SC2312 # pipefail is on
grep -rlF "$folder" "$planted" | xargs sed -i "s|$folder|$planted|g"
sed -i 's|^tools: \[|&"no_such_tool",|' "$planted/kit/roles/agents/lead.md"
status=$(start "$planted")
[ "$status" = 3 ] || fail "a lead with an unknown tool ends with exit code $status, not 3"
sed -i '/^description:/d' "$planted/kit/skills/architect/SKILL.md" "$planted/kit/roles/agents/engineer.md"
report=$(validate "$planted/kit" "$skills" 0 1)
[[ $report == *architect*description* ]] || fail "agy accepts a skill with no description: $report"
report=$(validate "$planted/kit/roles" 0 "$agents" 0)
[[ $report == *engineer*description* ]] || fail "agy accepts an agent with no description: $report"
