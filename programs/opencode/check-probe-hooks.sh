# shellcheck shell=bash disable=SC2154,SC2312 # default.nix sets the inputs, and a masked failure fails the assertion around it
# checks.probe-opencode-hooks: the pinned OpenCode's hook contract, as
# checks.probe-agents-hooks is Claude Code's. It runs opencode-kategory-review
# ($kategory), the real binary, offline against the scripted model: the lead
# spawns a reviewer, which runs a shell call and hands back, and a second one,
# whose first request fails; then the lead prints its final text. Asserts:
#
# - every event of the hook vocabulary ($events) reaches the kernel, but those
#   OpenCode cannot send (`unsupported`), and none of those does;
# - each assistant message OpenCode stored that made a model call lands one
#   plugin usage row, keyed by its id;
# - differential: each session's rows sum to the tokens OpenCode itself stored
#   for it in `session_v2`, the table pr-review's "Cost per agent" reads.
#
# check-headless.sh holds the rows' counts to the scripted ones. This probe
# keeps no snapshot: what it holds is the vocabulary, not OpenCode's own
# payloads.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

# The events OpenCode 2.5.1 has no source for, as the plugin's known gaps say.
unsupported='["promptExpansion", "sessionEnded"]'

project=$HOME/project
mkdir -p "$project"
cd "$project"

jq -n --arg lead "$lead_model" --arg worker "$worker_model" \
  '{agents: [
    {model: $lead, match: "", turns: [
      {tool: "subagent", args: {description: "the scripted review", prompt: "Run the scripted command.", agent: "reviewer"}},
      {tool: "subagent", args: {description: "the failing review", prompt: "Fail at once.", agent: "reviewer"}},
      {text: "PROBE-DONE"}]},
    {model: $worker, match: "Fail at once.", turns: [{fail: "the scripted reviewer fails"}]},
    {model: $worker, match: "", turns: [
      {tool: "shell", args: {command: "echo probe", description: "the scripted command"}},
      {text: "The scripted command ran."}]}
  ]}' >"$work/script.json"
start_model "$work/script.json"
scripted_run "$kategory" "run the scripted probe"

# Every event: the kernel's hooks, whichever one each event reached.
seen=$(jq -sc 'map(select(.command[0] | endswith("/state-hook")) | .input | fromjson | .event) | unique' "$work/hooks.tap")
jq -en --argjson events "$events" --argjson unsupported "$unsupported" --argjson seen "$seen" \
  '$seen == ($events - $unsupported | sort)' >/dev/null ||
  fail "the kernel saw $seen, not the vocabulary $events less $unsupported"

# Usage: every row the stops carried. A lead that goes idle twice sends its
# rows again, which the kernel keeps once: a row sent twice must be the same.
rows=$(kernel_events stop | jq -sc '[.[] | select(.event == "agentStop") | .requests[]] | unique')
jq -e 'map(.request_id) | length == (unique | length)' <<<"$rows" >/dev/null || fail "a message's rows differ: $rows"

# The messages OpenCode stored that made a model call: an assistant message
# with tokens and an end. The failed reviewer's 400 is none.
db=$HOME/.opencode-kategory-review/data/opencode/opencode.db
calls=$(sqlite3 -json "$db" "SELECT id, session_id FROM session_message WHERE type = 'assistant'
  AND json_extract(data, '$.tokens') IS NOT NULL AND json_extract(data, '$.time.completed') IS NOT NULL")
jq -en --argjson rows "$rows" --argjson calls "$calls" \
  '($rows | map(.request_id) | sort) == ($calls | map(.id) | sort) and ($calls | length) > 0' >/dev/null ||
  fail "the rows are not one per assistant message: rows $rows, messages $calls"

# Differential: each session's rows, by kind, against session_v2's totals. A
# root session's also holds its title request's, which no plugin sees (a
# known gap): one scripted request's counts more.
sessions=$(sqlite3 -json "$db" 'SELECT id, parent_id, tokens_input AS input, tokens_cache_read AS cache_read,
  tokens_cache_write AS cache_write, tokens_output AS output, tokens_reasoning AS reasoning FROM session_v2')
jq -en --argjson rows "$rows" --argjson calls "$calls" --argjson sessions "$sessions" '
  def kinds: {input: .input_tokens, cache_read: .cache_read_input_tokens, cache_write: .cache_write_input_tokens,
    output: .output_tokens, reasoning: .reasoning_output_tokens};
  def plus($b): with_entries(.value += $b[.key]);
  def zero: {input: 0, cache_read: 0, cache_write: 0, output: 0, reasoning: 0};
  ($calls | map({(.id): .session_id}) | add) as $session_of
  | ($rows[0] | kinds) as $title
  | all($sessions[];
      .id as $id
      | reduce ($rows[] | select($session_of[.request_id] == $id) | kinds) as $row
          (if .parent_id == null then $title else zero end; plus($row))
        == del(.id, .parent_id))' >/dev/null ||
  fail "the rows do not sum to session_v2's tokens: rows $rows, messages $calls, sessions $sessions"
