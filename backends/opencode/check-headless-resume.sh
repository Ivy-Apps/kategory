# shellcheck shell=bash disable=SC2154,SC2312 # default.nix sets the inputs, and a masked failure fails the assertion around it
# checks.opencode-headless, its resume phase: a pr-review run, as the
# pr-review workflow drives it through review-loop ($review_loop), over the
# prelude's review world under $review_kategory against the scripted model.
# The lead hands the run over for context before its first spawn and ends
# its turn. The loop resumes the run in a fresh session, whose lead walks it
# to handback.done through the spawner. Asserts:
#
# - the loop ends 0 and the run is finished, in 2 sessions of at most 4;
# - session 2 is a fresh one: its brief is `state init --resume <run id>`,
#   and no brief asks for `--continue`;
# - its first `state next` prints the step, not a page of the handover.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

review_world

init="state init --notes $work/notes --flow pr-review --pr $pr_url --goal 'Review the PR.'"
handover="state handover --reason context --summary 'Fuel set, nothing spawned.' --next 'Spawn the skeptic.'"
# Session 2's lead reads the run id from the store, as the scripted model
# cannot echo it from its brief.
resume="state init --resume \"\$(state report review --pr $pr_url --json | jq -r .run.id)\""
first=(
  "$(shell_turn "$init")"
  "$(shell_turn "state record fuel.set balanced && state next")"
  "$(shell_turn "$handover")"
  "$(shell_turn "$handover --reviewed && state next")"
  '{"text": "HEADLESS-HANDED-OVER"}'
)
# This run's packet fits the one page the resume prints, so one `state next`
# brings the step. A longer packet, or a shell that gives commands a FIFO as
# stdout, needs more calls first: a page each, or a refusal then the page.
second=(
  "$(shell_turn "$resume")"
  "$(shell_turn "state next")"
  "$(spawn_turn '[{"role": "skeptic", "prompt": "Topic: the risk in hello.txt."}]')"
  "$(shell_turn "state next && state requirement add --source pr_body 'hello.txt says bye.' && state record review_plan.done docs-only R1 --sweep-hit && state next && state record risk/notes.done && state next && state record owners.done && state next")"
  "$(spawn_turn '[]')"
  "$(shell_turn "state next && state record triage.done --verdict R1=met && state next && state record handback.done --assessment 'The scripted review.' && state next")"
  '{"text": "HEADLESS-RESUME-DONE"}'
)
jq -n --arg lead "$lead_model" --arg worker "$worker_model" \
  --argjson first "$(printf '%s\n' "${first[@]}" | jq -s .)" \
  --argjson second "$(printf '%s\n' "${second[@]}" | jq -s .)" \
  '{agents: [
    {model: $lead, match: "state init --resume", turns: $second},
    {model: $lead, match: "", turns: $first},
    {model: $worker, match: "Reviewer: G1", turns: [{text: "READY\n## Coverage\nhello.txt\n## Findings\nnone\n## Requirements\nR1 Met hello.txt says bye"}]},
    {model: $worker, match: "Reviewer: ", turns: [{text: "READY\n## Coverage\nhello.txt\n## Findings\nnone"}]},
    {model: $worker, match: "", turns: [{text: "READY hello.txt says bye\n\n- hello.txt holds one line, bye."}]}
  ]}' >"$work/script.json"
start_model "$work/script.json"

cd "$work/repo"
status=0
with_scripted_model timeout 300 "$review_loop" --store "$review_store" --pr "$pr_url" \
  --sha "$(git rev-parse HEAD)" --fuel balanced \
  --init "$init" --log "$work/run.out" -- "$review_kategory" run --auto --agent review-lead \
  >"$work/loop.out" 2>"$work/loop.err" || status=$?
[ "$status" = 0 ] || fail "review-loop exited $status: $(cat "$work/loop.out" "$work/loop.err") $(tail -c 3000 "$work/run.out")"
grep -qF HEADLESS-RESUME-DONE "$work/run.out" || fail "session 2 did not print its final text: $(tail -c 3000 "$work/run.out")"

review_report >"$work/report.json" ||
  fail "the run did not finish: $(cat "$work/report.json")"
run=$(jq -r .run.id "$work/report.json")
jq -e '.version == 3 and .run.status == "finished" and .progress.kind == "complete"' "$work/report.json" >/dev/null ||
  fail "the run's v3 report is not finished and complete: $(cat "$work/report.json")"

# The lead's sessions, by the session ids its shell calls reached the
# kernel's hook with: two, each its own, the second told to resume the run.
sessions=$(kernel_events bind | jq -sc '[.[] | select(.agent == null) | .session] | unique')
jq -e 'length == 2' <<<"$sessions" >/dev/null || fail "not 2 lead sessions of at most 4: $sessions"
briefs=$(jq -sc --arg lead "$lead_model" '[.[] | select(.model == $lead) | .brief] | unique' "$work/requests")
jq -e --arg resume "state init --resume $run" 'any(.[]; contains($resume))' <<<"$briefs" >/dev/null ||
  fail "no session resumed run $run: $briefs"
jq -e 'all(.[]; contains("--continue") | not)' <<<"$briefs" >/dev/null || fail "a session continued the last: $briefs"
step=$(jq -sr --arg lead "$lead_model" 'map(select(.model == $lead and (.brief | contains("state init --resume"))) | .results[1] // empty) | first' "$work/requests")
[[ $step == "SPAWN "* ]] || fail "session 2's first state next did not print its step: $step"

echo "opencode-headless-check: resume phase all good"
