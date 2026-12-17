# shellcheck shell=bash disable=SC2154,SC2312 # default.nix sets the inputs, and a masked failure fails the assertion around it
# checks.opencode-headless, its first phase: runs opencode-kategory-review
# ($kategory), the headless flavor without browser QA, offline in a fresh
# HOME, with nobody there, and asserts:
#
# - `debug config` reads no config of the project's own and turns snapshots
#   off, and `debug agents` denies the lead the question tool;
# - `run --auto` against a scripted model ($scripted_model) exits 0 with no
#   step waiting for a person. The model sits on loopback, in place of
#   DeepSeek's API. KATEGORY_LEAD_MODEL and KATEGORY_WORKER_MODEL name two of
#   its models: the lead, on the first, spawns one reviewer, which runs a shell
#   call and reads x.py on the second, and the lead prints its final text;
# - the lead's skills are the flavor's, none from the project's
#   .agents/skills;
# - its plugin ($plugin) runs this flavor's hooks ($hook_manifest): the
#   project's .claude/rules reach no tool result. check-headless-review.sh
#   asserts the kernel's gate on a lead with no run;
# - the lead's prose, the headless profile's with it, reaches the lead's
#   requests and no worker's;
# - a second run, a root running as the engineer, gets each top-level heading
#   of lead.md once between its own prompt and the lead's prose;
# - the adapter tells the kernel each model: the lead's sessionStart names
#   the lead's, the spawn's beforeTool the worker's, each with its provider;
#   every event of the lead names the agent it runs as (`lead_role`);
# - each agent's last stop carries one usage row per request it made, with
#   the scripted counts.
#
# check-headless-review.sh is the second phase.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

project=$HOME/project
mkdir -p "$project"
cd "$project"

# A reviewed PR's own config, skill and rules, which must not load.
echo '{"username": "project-config-loaded"}' >opencode.json
mkdir -p .agents/skills/pr-skill .claude/rules
printf -- '---\nname: pr-skill\ndescription: must not load\n---\n' >.agents/skills/pr-skill/SKILL.md
printf -- 'RULE-ALWAYS\n' >.claude/rules/always.md
printf -- '---\npaths:\n  - "**/*.py"\n---\nRULE-PY\n' >.claude/rules/py.md
printf 'print("x")\n' >x.py
"$kategory" debug config >config.json
"$kategory" debug agents >agents.json
# Config sources: the flavor's own files, none of the project's.
jq -e --arg project "$project" 'all(.[]; .path | startswith($project) | not)' config.json >/dev/null ||
  fail "the project's opencode.json loaded: $(jq -c 'map(.path)' config.json)"
jq -e 'all(.[]; .info.skills == null)' config.json >/dev/null || fail "the config names skill paths: $(jq -c 'map(.info.skills)' config.json)"
jq -e 'any(.[]; .info.snapshots == false)' config.json >/dev/null || fail "snapshots are on"
# The last matching rule wins: the lead's last question rule denies it.
jq -e '.[] | select(.id == "build") | [.permissions[] | select(.action == "question")] | last | .effect == "deny"' \
  agents.json >/dev/null || fail "the question tool is not denied"
grep -qF "$hook_manifest" "$plugin" || fail "the plugin does not run this flavor's hooks"

marker=HEADLESS-MARKER
final_text="HEADLESS-DONE: the scripted run ended"
# The lead spawns one reviewer, which runs one shell call, and the lead
# prints its final text. A second run, as the engineer, only replies.
engineer_brief=HEADLESS-ENGINEER
jq -n --arg lead "$lead_model" --arg worker "$worker_model" \
  --arg command "echo $marker > marker.txt" --arg final "$final_text" --arg read "$project/x.py" \
  --arg engineer "$engineer_brief" \
  '{agents: [
    {model: $lead, match: $engineer, turns: [{text: "done"}]},
    {model: $lead, match: "", turns: [
      {tool: "subagent", args: {description: "the scripted review", prompt: "Run the scripted command.", agent: "reviewer"}},
      {text: $final}]},
    {model: $worker, match: "", turns: [
      {tool: "shell", args: {command: $command, description: "the scripted command"}},
      {tool: "read", args: {path: $read}},
      {text: "The scripted command ran."}]}
  ]}' >"$work/script.json"
start_model "$work/script.json"

scripted_run "$kategory" "run the scripted review"
[ "$(cat marker.txt 2>/dev/null)" = "$marker" ] || fail "the reviewer's shell call did not run: $(tail -c 2000 "$work/run.out" "$work/run.err")"
grep -qF "$final_text" "$work/run.out" || fail "run did not print the final text: $(cat "$work/run.out")"
jq -se --arg model "$lead_model" 'any(.[]; .model == $model)' "$work/requests" >/dev/null ||
  fail "no request ran on the lead's model: $(jq -c .model "$work/requests")"
jq -se --arg model "$worker_model" 'any(.[]; .model == $model)' "$work/requests" >/dev/null ||
  fail "no request ran on the worker's model: $(jq -c .model "$work/requests")"
# The lead's prose, the headless profile's with it, reaches the lead's
# requests only: a worker runs on its role's prose alone.
prose='# No user is present'
jq -se --arg model "$lead_model" --arg prose "$prose" \
  'all(.[] | select(.model == $model); .system | contains($prose))' "$work/requests" >/dev/null ||
  fail "a lead request lacks the headless prose"
jq -se --arg model "$worker_model" --arg prose "$prose" \
  'all(.[] | select(.model == $model); .system | contains($prose) | not)' "$work/requests" >/dev/null ||
  fail "a worker request holds the lead's prose"

# The lead's skills hold the flavor's and not the PR's.
jq -se --arg model "$lead_model" \
  'map(select(.model == $model)) | length > 0 and all(.[]; .system | contains("<id>engineer</id>") and (contains("pr-skill") | not))' \
  "$work/requests" >/dev/null || fail "the lead's skills miss the flavor's or hold the PR's .agents/skills skill"
# The plugin runs the adapter's after hook on the reviewer's read of x.py:
# the PR's .claude/rules reach no tool result.
jq -se 'any(.[]; .results | any(contains("print(\"x\")")))' "$work/requests" >/dev/null ||
  fail "the reviewer's read of x.py returned nothing"
jq -se 'all(.[]; .results | all(contains("RULE-") | not))' "$work/requests" >/dev/null ||
  fail "the PR's .claude/rules reached a tool result"

# The events the adapter sent the kernel.
started=$(kernel_events resume)
spawned=$(kernel_events spawn)
jq -se --arg model "$lead_model" \
  'any(.[]; .event == "sessionStart" and .request_model == $model and .provider_name == "deepseek")' \
  <<<"$started" >/dev/null || fail "no sessionStart named the lead's model: $started"
jq -se --arg model "$worker_model" \
  'any(.[]; .tool == "delegate" and .input.model == $model and .provider_name == "deepseek")' \
  <<<"$spawned" >/dev/null || fail "no spawn named the worker's model: $spawned"
# The lead runs as OpenCode's default agent, which its first message names:
# the plugin sends it, so every lead event names it as `lead_role`.
jq -se 'all(.[]; .agent != null or .lead_role == "build") and any(.[]; .agent == null)' \
  <<<"$started$spawned" >/dev/null || fail "a lead event named no lead_role build: $started$spawned"

# Usage: each agent's last stop carries one plugin row per request it made,
# each with the scripted model's counts (scripted-model.py's USAGE), raw.
stops=$(kernel_events stop | jq -sc '[.[] | select(.event == "agentStop")] | group_by(.agent.role) | map(last)')
jq -e 'length == 2 and all(.[].requests[];
    .source == "plugin" and .input_tokens == 700 and .cache_read_input_tokens == 300
    and .output_tokens == 50 and .reasoning_output_tokens == 20)' <<<"$stops" >/dev/null ||
  fail "a stop's usage rows are not the scripted counts: $stops"
for model in "$lead_model" "$worker_model"; do
  made=$(jq -s --arg model "$model" 'map(select(.model == $model)) | length' "$work/requests")
  jq -e --arg model "$model" --argjson made "$made" \
    'any(.[]; [.requests[] | select(.model == $model) | .request_id] | unique | length == $made)' \
    <<<"$stops" >/dev/null || fail "no stop holds one row per request of $model ($made): $stops"
done

# A root running as the engineer gets the engineer's own prompt and the
# lead's prose its prompt lacks: each top-level heading of lead.md once,
# none sent twice, none lost. Code fences skipped, as a shell comment there
# starts with `# ` too.
scripted_run "$kategory" --agent engineer "$engineer_brief"
headings=$(awk '/^ *```/ { fence = !fence; next } !fence && /^# /' "${plugin%/plugin/kategory.js}/lead.md" |
  jq -Rsc 'split("\n") | map(select(. != ""))')
jq -se --arg brief "$engineer_brief" --argjson headings "$headings" \
  'map(select(.brief | contains($brief))) | length > 0 and all(.[]; (.system | split("\n")) as $lines
    | all($headings[]; . as $heading | [$lines[] | select(. == $heading)] | length == 1))' \
  "$work/requests" >/dev/null || fail "a root engineer's request holds a heading of lead.md other than once: $headings"

echo "opencode-headless-check: first phase all good"
