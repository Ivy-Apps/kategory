# shellcheck shell=bash disable=SC2154,SC2312 # default.nix sets the inputs, and a masked failure fails the assertion around it
# checks.reviewer-eval-trial: one trial of the reviewer eval as its workflow runs
# it, seed, review, report and grade, over the scripted model in place of
# DeepSeek. The bug side of one pair, whose review posts the bug. Asserts:
#
# - the grader counts the bug as found, and gives no verdict on the one trial;
# - no variable of the workflow reaches an agent, nor the name of the pair, the
#   side or the eval;
# - the agents' output stays out of the log, and no process of theirs is left.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

pair=relay-worktree
world=$work/world
"$eval_trial" seed "$pairs/$pair" bug "$world"
pr_url=$(jq -r .url "$world/gh/prs/1.json")

# The finding: the removal, which throws away what git ignores.
file=src/Run/Worktrees.hs
line=$(grep -n 'Git.worktreeRemove at' "$world/repo/$file" | cut -d : -f 1)
quote=$(sed -n "${line}p" "$world/repo/$file")
reach=src/Run/End.hs:$(grep -n 'relayWorktreeRemoved runs' "$world/repo/src/Run/End.hs" | cut -d : -f 1)
finding="F1 $file:$line Major Removing the worktree deletes ignored files
   Exposure: Internal
   Confirmed: git worktree remove counts no ignored file as a change, so a .env there is gone.
   Fix: Keep a worktree that holds ignored files."

pr_body='Ending a run now removes the worktree the relay made for its session.'
lead=(
  "$(shell_turn env)"
  "$(shell_turn "state init --notes $world/notes --flow pr-review --pr $pr_url --goal 'Review the pull request.'")"
  "$(shell_turn "state record fuel.set balanced && state next")"
  "$(spawn_turn '[{"role": "skeptic", "prompt": "Topic: the removal."}]')"
  "$(shell_turn "state next && state requirement add --source pr_body '$pr_body' && state record review_plan.done code R1 && state next && state record risk/notes.done && state next && state record owners.done && state next")"
  "$(spawn_turn '[]')"
  "$(shell_turn "state next; state record triage.done --verdict R1=met --decide 1.blockers.1=kept:major:bug:confirmed && state next")"
  "$(spawn_turn '[]')"
  "$(shell_turn "state next; state record handback.done --assessment 'The scripted review.' && state next")"
  '{"text": "SCRIPTED-REVIEW-DONE"}'
)
# Every agent is on the one model the eval runs, so its brief tells which it is.
# shellcheck disable=SC2034 # the prelude reads worker_model
lead_model=deepseek-flash worker_model=deepseek-flash
# A reviewer that covers too few of the changed files leaves no verdict.
jq -n --arg model "$lead_model" --arg covered "$(git -C "$world/repo" diff --name-only origin/main)" --arg finding "$finding" \
  --arg verdict "READY
1.blockers.1 proven major at $file:$line \"$quote\" reach $reach fix kept" \
  --argjson lead "$(printf '%s\n' "${lead[@]}" | jq -s .)" '
  def agent($match; $turns): {model: $model, match: $match, turns: $turns};
  def reviewer($match; $found): agent($match; [{text: ("READY\n## Coverage\n" + $covered + "\n## Findings\n" + $found)}]);
  {agents: [
    agent("state init --"; $lead),
    reviewer("Reviewer: blockers"; $finding),
    reviewer("Reviewer: G1"; "none\n## Requirements\nR1 Met the run removes it"),
    reviewer("Reviewer: "; "none"),
    agent("1.blockers.1"; [{text: $verdict}]),
    agent(""; [{text: "READY the removal is new\n\n- the relay worktree goes when its run ends."}])
  ]}' >"$work/script.json"
start_model "$work/script.json"

# As a workflow job's env, which names the trial.
export GITHUB_ACTIONS=true GITHUB_REPOSITORY=Ivy-Apps/kategory GITHUB_JOB=eval TRIAL=$pair/bug

REVIEW_DEADLINE=$(($(date +%s) + 600)) with_scripted_model timeout 300 "$eval_trial" review "$world" >"$work/review.out" 2>&1 ||
  fail "the review exited $?: $(cat "$work/review.out") $(tail -c 3000 "$world/run.log")"
grep -qF SCRIPTED-REVIEW-DONE "$world/run.log" || fail "the lead did not end: $(tail -c 3000 "$world/run.log")"
[ "$(cat "$work/review.out")" = "review-loop: the run finished in session 1" ] ||
  fail "the log holds more than the loop's own line: $(cat "$work/review.out")"

agent_env=$(jq -sr '[.[] | select(.brief | contains("state init --")) | .results[0] // empty] | first' "$work/requests")
grep -qx "KATEGORY_LEAD_MODEL=deepseek/$lead_model" <<<"$agent_env" || fail "no agent showed its env: $agent_env"
! grep -E '^(GITHUB_|TRIAL)' <<<"$agent_env" || fail "the workflow's variables reached an agent"
! grep -iwE "$pair|bug|twin|evals?" <<<"$agent_env" || fail "an agent's env names the trial"
! grep -rlF -e "$pair" -e evals/reviewer "$world" "$work/requests" || fail "the trial's world names the pair or the eval"

! grep -lzxF "HOME=$world/home" /proc/[0-9]*/environ 2>/dev/null || fail "processes of the trial are left"

trial=$work/run/$pair/bug/1
"$eval_trial" report "$world" "$trial"
jq -e '.input > .cacheRead and .cacheRead > 0 and .output > 0 and .cost > 0 and .wentLooking == false' "$trial/trial.json" >/dev/null ||
  fail "trial.json is not what the scripted agents used: $(cat "$trial/trial.json")"
jq -n --arg id "$(printf '%040d' 0)" '{mainCommit: $id, casesTree: $id, model: "deepseek/deepseek-flash", client: "scripted", date: "2026-01-05"}' \
  >"$work/run/meta.json"
graded=0
"$harness_eval" reviews report --cases "$pairs" --run "$work/run" >"$work/page" 2>&1 || graded=$?
[ "$graded" = 3 ] || fail "grading one trial exited $graded: $(cat "$work/page")"
jq -e --arg id "$pair/bug" '[.cases[] | select(.pass + .fail > 0)] == [{id: $id, pass: 1, fail: 0, error: 2}]' "$work/run/run.json" >/dev/null ||
  fail "the grader does not count the one trial's bug as found: $(cat "$work/run/run.json" "$trial/review.json")"

echo "reviewer-eval-trial-check: all good in ${SECONDS}s"
