# shellcheck shell=bash disable=SC2154,SC2310,SC2312 # check.nix sets the inputs, and a masked failure fails the assertion around it
# checks.opencode: runs opencode-kategory ($kategory) offline in a fresh HOME
# and asserts on what OpenCode itself reports - `debug config`, `debug
# agents` - and on one `run --auto` against the scripted model
# ($scripted_model), set up as headless-prelude.sh does:
#
# - every role ($tiers) is a subagent, one that leads a flow ($lead_roles)
#   mode `all`, on its tier's model or its spawner's, and a project's
#   opencode.json is a config source for the lead's model;
# - every skill ($skills) reaches the lead, and none of the user's ~/.claude,
#   ~/.agents or ~/.config/opencode is read, but the project's .agents/skills
#   is. check-headless.sh asserts a launch with
#   OPENCODE_DISABLE_PROJECT_CONFIG set reads neither it nor .claude/rules;
# - subagent_depth is set, and every instructions path in the store exists;
# - a role that may only read ($read_only_role) gets no tool that runs a
#   shell, edits or spawns, nor the reviewer one that edits, and the lead
#   loads a skill;
# - the plugin loads from the store: a shell gets the user's XDG dirs back,
#   keeps the moved state dir, finds state, ctx and qa-node, and names the
#   root session and the spawner tool;
# - its hooks reach the guards: a session's shell history and model calls
#   reach the wait and context guards, and a project's .claude/rules reach the
#   tool result that touches a file they name, once per session.
#   check-headless-review.sh asserts the kernel's gate on a lead with no run.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, check.nix names it
source "$prelude"
project=$HOME/project
mkdir -p "$project"
cd "$project"

fail() {
  echo "opencode-check: $*" >&2
  exit 1
}

# What the user has and opencode-kategory must not read.
for dir in .claude/skills/leak-claude .agents/skills/leak-agents; do
  mkdir -p "$HOME/$dir"
  printf -- '---\nname: %s\ndescription: must not load\n---\n' "${dir##*/}" >"$HOME/$dir/SKILL.md"
done
mkdir -p "$HOME/.config/opencode/agents"
printf -- '---\ndescription: must not load\nmode: subagent\n---\n' >"$HOME/.config/opencode/agents/leak.md"

# What the project brings and opencode-kategory loads: its skill, listed, and
# its rule for Python files, attached once a tool touches one.
mkdir -p "$project/.agents/skills/repo-skill" "$project/.claude/rules"
printf -- '---\nname: repo-skill\ndescription: the project skill\n---\n' >"$project/.agents/skills/repo-skill/SKILL.md"
printf -- '---\npaths:\n  - "**/*.py"\n---\nRULE-PY\n' >"$project/.claude/rules/py.md"

# The read-only role, in the project's config dir.
project_config=$project/.opencode
mkdir -p "$project_config/agents"
cp "$read_only_role" "$project_config/agents/read-only.md"
printf 'print("x")\n' >"$project/x.py"
echo a >"$project/a.txt"

# One dir the user set and two left to their defaults.
export XDG_CONFIG_HOME=$HOME/user-config
unset XDG_DATA_HOME XDG_CACHE_HOME XDG_STATE_HOME

# The flavor's own config file, among the sources OpenCode read.
config_dir=${plugin%/plugin/kategory.js}
"$kategory" debug config >config.json
jq -e --arg path "$config_dir/opencode.json" '[.[] | select(.path == $path)] | length == 1' config.json >/dev/null ||
  fail "the flavor's opencode.json is not a config source: $(jq -c 'map(.path)' config.json)"
own_config() {
  jq --arg path "$config_dir/opencode.json" ".[] | select(.path == \$path) | .info | $1" config.json
}
own_config '.experimental.subagent_depth >= 3' | grep -qx true || fail "subagent_depth is not set"
# /undo and revert need snapshots: only the review flavor turns them off.
own_config '.snapshots != false' | grep -qx true || fail "snapshots are off"
own_config '.instructions | map(select(startswith("/") | not)) == ["CLAUDE.md"]' | grep -qx true ||
  fail "instructions do not name the project's CLAUDE.md"
own_config '.instructions[] | select(startswith("/"))' | jq -r . >absolute
[ -s absolute ] || fail "instructions name no file in the store"
while read -r file; do
  [ -f "$file" ] || fail "instructions name $file, which does not exist"
done <absolute
[ "$(own_config '.model | "\(.providerID)/\(.model)"' | jq -r .)" = deepseek/deepseek-v4-pro ] ||
  fail "the lead is not on deepseek-v4-pro"

# A project's own opencode.json is a config source too, so it can pick the
# lead's model: OpenCode 2.5.1 reads the config dir as the lowest layer.
own_model=$HOME/own-model
mkdir -p "$own_model"
echo '{"model": "deepseek/deepseek-flash"}' >"$own_model/opencode.json"
(cd "$own_model" && "$kategory" debug config) >own-model.json
jq -e --arg path "$own_model/opencode.json" 'any(.[]; .path == $path)' own-model.json >/dev/null ||
  fail "a project's opencode.json is no config source: $(jq -c 'map(.path)' own-model.json)"

# Each role as OpenCode resolved it.
"$kategory" debug agents >agents.json
model_of_tier() {
  case $1 in
    small | medium) echo deepseek/deepseek-flash ;;
    large) echo deepseek/deepseek-v4-pro ;;
    null) echo inherited ;;
    *) fail "unknown tier $1" ;;
  esac
}
for role in $(jq -r 'keys[]' <<<"$tiers"); do
  jq --arg role "$role" '.[] | select(.id == $role)' agents.json >role.json
  [ -s role.json ] || fail "$role is no agent"
  mode=$(jq -r --arg role "$role" 'if index($role) then "all" else "subagent" end' <<<"$lead_roles")
  jq -e --arg mode "$mode" '.mode == $mode' role.json >/dev/null || fail "$role is not mode $mode"
  want=$(model_of_tier "$(jq -r --arg role "$role" '.[$role]' <<<"$tiers")")
  got=$(jq -r '.model // empty | "\(.providerID)/\(.id)"' role.json)
  [ "${got:-inherited}" = "$want" ] || fail "$role runs on ${got:-inherited}, not $want"
done
jq -e 'all(.[]; .id != "leak")' agents.json >/dev/null || fail "the agent from ~/.config/opencode loaded"

# One scripted run. The lead loads a skill that leads no flow, so the
# kernel's gate holds none of its spawns (check-headless-review.sh asserts
# that gate), reads a.txt and x.py twice, runs past 300k of context, and
# spawns three workers: an implementer, which probes its shell, reads CI
# twice and reads x.py in its own session, and the read-only role and the
# reviewer, which only answer. A worker whose tier inherits runs on the
# lead's model, so each worker is scripted on both.
# shellcheck disable=SC2016 # expanded by the shell OpenCode runs
probe='printf "%s\n" "$XDG_CONFIG_HOME" "$XDG_DATA_HOME" "$XDG_CACHE_HOME" "$XDG_STATE_HOME" "$STATE_SESSION" "$STATE_SPAWNER"
for program in state ctx qa-node; do command -v "$program" >/dev/null && echo "$program"; done
state dump probe >/dev/null 2>&1 || true'
read_turn() {
  jq -cn --arg path "$project/$1" '{tool: "read", args: {path: $path}}'
}
spawn() {
  jq -cn --arg agent "$1" '{tool: "subagent", args: {description: $agent, prompt: ("SCRIPTED " + $agent), agent: $agent}}'
}
gh_status='gh run view 1'
lead_brief="run the scripted check"
lead_turns=(
  '{"tool": "skill", "args": {"id": "report"}}'
  "$(read_turn a.txt)"
  "$(read_turn x.py)"
  "$(read_turn x.py | jq -c '. + {prompt_tokens: 305000}')"
  "$(read_turn a.txt | jq -c '. + {prompt_tokens: 306000}')"
  "$(read_turn a.txt | jq -c '. + {prompt_tokens: 306000}')"
  "$(spawn implementer)"
  "$(spawn read-only)"
  "$(spawn reviewer)"
  '{"text": "SCRIPTED-DONE"}'
)
implementer_turns=(
  "$(shell_turn "{ $probe; } >$HOME/shell.out")"
  "$(shell_turn "$gh_status")"
  "$(shell_turn "$gh_status")"
  "$(read_turn x.py)"
  '{"text": "probed"}'
)
jq -n --arg lead "$lead_model" --arg worker "$worker_model" --arg brief "$lead_brief" \
  --argjson lead_turns "$(printf '%s\n' "${lead_turns[@]}" | jq -s .)" \
  --argjson implementer_turns "$(printf '%s\n' "${implementer_turns[@]}" | jq -s .)" \
  '{agents: ([{model: $lead, match: $brief, turns: $lead_turns}] + ([$lead, $worker] | map(
    {model: ., match: "SCRIPTED implementer", turns: $implementer_turns},
    {model: ., match: "SCRIPTED", turns: [{text: "answered"}]})))}' >"$work/script.json"
start_model "$work/script.json"
scripted_run "$kategory" "$lead_brief"
grep -qF SCRIPTED-DONE "$work/run.out" || fail "run did not print the final text: $(tail -c 2000 "$work/run.out")"

# The tool results each agent's last request holds, and its tools.
last_of() {
  jq -sc --arg match "$1" '[.[] | select(.brief | contains($match))] | last' "$work/requests"
}
lead=$(last_of "$lead_brief")
implementer=$(last_of "SCRIPTED implementer")
result() {
  jq -r --argjson n "$2" '.results[$n]' <<<"$1"
}

# Every skill reaches the lead but those its permissions deny it by name,
# the project's too, none of the user's.
skill_ids=$(jq -c '[.system | scan("<id>([^<]+)</id>") | .[0]]' <<<"$lead")
denied=$(jq -c '[.[] | select(.id == "build") | .permissions[] | select(.action == "skill" and .effect == "deny") | .resource]' agents.json)
missing=$(jq -c --argjson want "$skills" --argjson denied "$denied" '$want - . - $denied' <<<"$skill_ids")
[ "$missing" = "[]" ] || fail "skills missing: $missing"
jq -e 'index("leak-claude") == null and index("leak-agents") == null' <<<"$skill_ids" >/dev/null ||
  fail "a skill from ~/.claude or ~/.agents loaded: $skill_ids"
jq -e 'index("repo-skill") != null' <<<"$skill_ids" >/dev/null || fail "the project's .agents/skills skill is not listed"
[[ "$(result "$lead" 0)" == *'<skill_content name="Report">'* ]] || fail "the lead cannot load a skill: $(result "$lead" 0)"

# No agent gets a tool OpenCode 1.19.6 did not offer.
v2_only='^(automation_.*|classify|generate_image|generate_video|opencode_session_.*|opencode_worktree_.*)$'
jq -se --arg v2_only "$v2_only" 'all(.[]; all(.tools[].name; test($v2_only) | not))' "$work/requests" >/dev/null ||
  fail "an agent got a tool OpenCode 1.19.6 did not offer: $(jq -sc --arg v2_only "$v2_only" '[.[].tools[].name | select(test($v2_only))] | unique' "$work/requests")"

# The roles that may not: the read-only one runs no shell, edits and spawns
# nothing, and the reviewer edits nothing.
tools_of() {
  last_of "SCRIPTED $1" | jq -c '[.tools[].name]'
}
jq -e 'index("shell") == null and index("edit") == null and index("write") == null and index("patch") == null
  and index("subagent") == null and index("spawn_agents") == null' <<<"$(tools_of read-only)" >/dev/null ||
  fail "the read-only role may use a tool beyond reading: $(tools_of read-only)"
jq -e 'index("edit") == null and index("write") == null and index("patch") == null' <<<"$(tools_of reviewer)" >/dev/null ||
  fail "the reviewer may edit: $(tools_of reviewer)"

# What a shell sees, and whether `state` writes under the moved state dir.
lead_session=$(kernel_events resume | jq -rs 'map(select(.agent == null) | .session) | first')
printf '%s\n' "$HOME/user-config" "$HOME/.local/share" "$HOME/.cache" "$HOME/.opencode-kategory/state" \
  "$lead_session" spawn_agents state ctx qa-node >want.out
diff want.out "$HOME/shell.out" || fail "a shell sees the XDG dirs, root session, spawner or PATH above"
[ -f "$HOME/.opencode-kategory/state/state/kernel-v2.db" ] || fail "state did not use the moved state dir"
[ ! -e "$HOME/.local/state" ] || fail "something wrote the user's state dir"

# The session's shell history reaches the wait guard: a subagent reads CI once.
[[ "$(result "$implementer" 1)" != *"a subagent never waits on CI"* ]] ||
  fail "a subagent's first CI read was denied: $(result "$implementer" 1)"
[[ "$(result "$implementer" 2)" == *"a subagent never waits on CI"* ]] ||
  fail "a subagent read CI twice: $(result "$implementer" 2)"
# The session's model calls reach the context guard: it speaks as the context
# crosses 300k, not again while it stays past. It counts a call once it
# finishes, which may be after the call's own tool ran: the notice reaches
# that tool's result or the next one's.
told=$(jq -c '[.results[1:6][] | select(test("Context [0-9]+k"))]' <<<"$lead")
jq -e 'length == 1 and (.[0] | contains("Context 305k"))' <<<"$told" >/dev/null ||
  fail "the lead was not told once as it crossed 300k: $told"
# The project's .claude/rules reach the tool result that touches a file they
# name, labelled as OpenCode labels instructions, once per session.
rule_py="Instructions from: $project/.claude/rules/py.md"
[[ "$(result "$lead" 1)" != *RULE-PY* ]] || fail "a rule loaded before a file it names was touched: $(result "$lead" 1)"
[[ "$(result "$lead" 2)" == *"$rule_py"*RULE-PY* ]] || fail "reading x.py loaded no rule: $(result "$lead" 2)"
[[ "$(result "$lead" 3)" != *RULE-PY* ]] || fail "a rule loaded twice in one session: $(result "$lead" 3)"
[[ "$(result "$implementer" 3)" == *RULE-PY* ]] || fail "a new session got no rule: $(result "$implementer" 3)"

echo "opencode-check: all good"
