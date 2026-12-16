# shellcheck shell=bash disable=SC2154,SC2312 # default.nix sets the inputs, and a masked failure fails the assertion around it
# checks.opencode-headless, its review phase: a strict review, as the
# pr-review workflow starts it, end to end under $review_kategory, the review
# flavor with harness-dry-run's fake gh, against the scripted model. Its
# spawns all go through the spawner tool ($spawner), which starts what the
# kernel's ready list holds: the skeptic alone, then the two locked
# reviewers of a docs-only diff at Balanced. One reviewer hangs and the other
# fails at once. Asserts:
#
# - the run terminates: OpenCode exits 0, as REVIEW_DEADLINE, under a minute
#   off, makes the spawner abort the hung reviewer, and the kernel counts each
#   attempt failed until its attempts run out;
# - its report's verdict is incomplete;
# - the lead's edit before its run exists is denied;
# - the lead's own task call is denied: in this run only the spawner spawns.
#
# The world is the prelude's `review_world`.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

review_world

# The lead's turns: an edit before its run exists, which the kernel's gate
# denies. Then, as the pr-review workflow's prompt asks: init, then each
# bash call walks the flow to its next spawn, which the spawner tool starts.
# Its own task call between is denied. The skeptic's brief holds the lead's
# topic; each reviewer's names its slot.
hung=house-rules
failed=blockers
lead_task=HEADLESS-LEAD-TASK
init="state init --notes $work/notes --flow review --pr $pr_url"
turns=(
  "$(jq -cn --arg path "$work/repo/hello.txt" '{tool: "edit", args: {path: $path, oldString: "bye", newString: "edited"}}')"
  "$(shell_turn "$init")"
  "$(shell_turn "state record fuel.set balanced && state next && state record risk.research && state next")"
  "$(jq -cn --arg prompt "$lead_task" '{tool: "subagent", args: {description: "a lead spawn", prompt: $prompt, agent: "skeptic"}}')"
  "$(spawn_turn '[{"role": "skeptic", "prompt": "Topic: the risk in hello.txt."}]')"
  "$(shell_turn "state next && state record risk.enough && state next && state record risk/notes.done && state next && state requirement add --source pr_body 'hello.txt says bye.' && state record review_plan.done docs-only R1 --sweep-hit && state next")"
  "$(spawn_turn '[]')"
  "$(shell_turn "state next && state record triage.done --verdict R1=met && state next && state record handback.done --assessment 'The scripted review.' && state next")"
  '{"text": "HEADLESS-REVIEW-DONE"}'
)
printf '%s\n' "${turns[@]}" | jq -s --arg lead "$lead_model" --arg worker "$worker_model" \
  --arg hung "Reviewer: $hung" --arg failed "Reviewer: $failed" \
  '{agents: [
    {model: $lead, match: "", turns: .},
    {model: $worker, match: $hung, turns: [{hang: true}]},
    {model: $worker, match: $failed, turns: [{fail: "the scripted reviewer fails"}]},
    {model: $worker, match: "Reviewer: G1", turns: [{text: "READY\n## Coverage\nhello.txt\n## Findings\nnone\n## Requirements\nR1 Met hello.txt says bye"}]},
    {model: $worker, match: "", turns: [{text: "READY hello.txt says bye\n\n- hello.txt holds one line, bye."}]}
  ]}' >"$work/script.json"
start_model "$work/script.json"

cd "$work/repo"
# The step's deadline 48 s off: a child's is three quarters of the way, so
# the hung reviewer is aborted about 36 s after init, and each later attempt
# of it at once.
REVIEW_DEADLINE=$(($(date +%s) + 48)) \
  scripted_run "$review_kategory" --agent review-lead "$(printf '%s\nFuel: balanced' "$init")"

grep -qF HEADLESS-REVIEW-DONE "$work/run.out" || fail "run did not print the final text: $(tail -c 2000 "$work/run.out")"

# The report pr-review.yml reads, from the run store the wrapper moved.
review_report >"$work/report.json" ||
  fail "no report: $(tail -c 3000 "$work/run.err")"
jq -e --arg hung "$hung" --arg failed "$failed" \
  '.version == 3 and .progress.kind == "complete" and .verdict == "incomplete" and ([.shortfalls[] | select(.kind == "slot_failed") | .reviewer] | sort == ([$hung, $failed] | sort))' \
  "$work/report.json" >/dev/null || fail "the review's v3 report is not complete and incomplete on its two failed reviewers: $(cat "$work/report.json")"

# The kernel's gate, through the plugin: the edit before init was denied.
jq -se --arg lead "$lead_model" 'any(.[]; .model == $lead and (.results | any(contains("this lead has no run"))))' \
  "$work/requests" >/dev/null || fail "the lead's edit before its run was not denied"
[ "$(cat "$work/repo/hello.txt")" = bye ] || fail "the lead's edit before its run changed hello.txt"

# Every spawn but the lead's own task call came from the spawner, the
# skeptic and each reviewer among them, no researcher; the lead's call never
# reached a model.
spawned=$(kernel_events spawn | jq -sc '[.[] | select(.event == "beforeTool") | {origin, role: .input.subagent_type}]')
jq -e '[.[] | select(.origin == "agent")] == [{origin: "agent", role: "skeptic"}]' <<<"$spawned" >/dev/null ||
  fail "the lead's own spawn did not reach the kernel once: $spawned"
jq -e '[.[] | select(.origin == "spawner") | .role] | unique == ["blockers-reviewer", "house-rules-reviewer", "requirement-reviewer", "skeptic"]' \
  <<<"$spawned" >/dev/null || fail "the spawner did not start each agent: $spawned"
jq -se --arg task "$lead_task" 'all(.[]; .brief | contains($task) | not)' "$work/requests" >/dev/null ||
  fail "the lead's own spawn ran: the kernel did not deny it"

echo "opencode-headless-check: review phase all good"
