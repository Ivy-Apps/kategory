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

# start <folder> <seconds>: runs its lead with a model that does not answer. agy
# exits 3 at once on a tool it does not know, which `validate` accepts, and 1 on an
# unknown agent. Else it retries the model until the time is up: 124.
start() {
  local seconds=$2 gemini settings status=0
  gemini=$(mktemp -d "$work/gemini.XXXX")
  ln -s "$1/config" "$gemini/config"
  # The model provider is what a run with a key, not a login, needs.
  # shellcheck disable=SC2312 # pipefail is on
  settings=$(jq --arg home "$HOME" --arg cwd "$PWD" -f "$settings_filter" "$1/settings.json" |
    jq -c '.modelProvider = "gemini"')
  GEMINI_API_KEY=none GOOGLE_GEMINI_BASE_URL=http://127.0.0.1:9 \
    timeout "$seconds" agy --gemini_dir "$gemini" --agent "$lead" --settings "$settings" \
    -p hello </dev/null >"$work/log" 2>&1 || status=$?
  echo "$status"
}

report=$(validate "$folder/kit" "$skills" 0 1)
[ "$report" = ok ] || fail "agy finds a fault in the skills or the prompt hook: $report"
report=$(validate "$folder/kit/roles" 0 "$agents" 0)
[ "$report" = ok ] || fail "agy finds a fault in the agents: $report"
status=$(start "$folder" 10)
if [ "$status" != 124 ]; then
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
# It ends on its own, but on a busy machine 10 s were too few.
status=$(start "$planted" 120)
[ "$status" = 3 ] || fail "a lead with an unknown tool ends with exit code $status, not 3"
sed -i '/^description:/d' "$planted/kit/skills/architect/SKILL.md" "$planted/kit/roles/agents/engineer.md"
report=$(validate "$planted/kit" "$skills" 0 1)
[[ $report == *architect*description* ]] || fail "agy accepts a skill with no description: $report"
report=$(validate "$planted/kit/roles" 0 "$agents" 0)
[[ $report == *engineer*description* ]] || fail "agy accepts an agent with no description: $report"
