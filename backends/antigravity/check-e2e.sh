# shellcheck shell=bash disable=SC2154,SC2016,SC2312
# (default.nix sets the inputs, the jq filters have variables of their own, and a
# turn that could not be built is missing from its agent's results.)
# checks.antigravity-e2e: the packages as a user starts them. The launcher runs
# the real agy, hooks and `state` against the scripted model, and whole chains of
# agents hand back through the run store.
#
# Inputs, besides the prelude's: $kategory and $review, the two launchers. On
# PATH: what the prelude needs, and `state`.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

home=$HOME/.antigravity-kategory

# ---- Projects ----------------------------------------------------------------

# One per lead: a worktree holds one unfinished run.
echo PLANTED-CLAUDE-MD >CLAUDE.md
echo PLANTED-AGENTS-MD >AGENTS.md
git add .
git commit -q -m base
for name in architect engineer limits review; do
  git clone -q "$project" "$HOME/$name"
  git -C "$HOME/$name" switch -q -c work
  git -C "$HOME/$name" commit -q --allow-empty -m change
done

# ---- /architect: four levels, two reviewers at once --------------------------

# Over what one message or one row of the store might hold.
long_report="READY ARCHITECT-ENGINEER-REPORT"$'\n'$(printf 'proof %.0s' $(seq 3000))END-OF-REPORT

architect_init="state init --flow architect --notes $work/architect --goal 'try a thing'"
engineer_init="state init --child --notes $work/architect-engineer --goal build"
architect_review_init="state init --flow review --child --base main --notes $work/architect-review --goal review"

# meets <own> <other>: ends once the other reviewer runs its own, so only if both
# are at work at the same time. The limit is for when they are not.
meets() {
  echo "touch $work/$1; timeout 30 bash -c 'until [ -e $work/$2 ]; do sleep 0.1; done' && echo both-at-work"
}
meet_turn() {
  # The longest agy waits before it puts a command in the background.
  shell_turn "$1" | jq -c '.args.WaitMsBeforeAsync = 10000'
}

architect_chain=(
  "$(agent ARCHITECT-LEAD \
    "$(shell_turn "$architect_init")" \
    "$(shell_turn "state record fuel.set low")" \
    "$(spawn_turn engineer $'ARCHITECT-ENGINEER\nFuel: low.')" \
    '{"text": "ARCHITECT-DONE", "after": "END-OF-REPORT"}')"
  "$(agent ARCHITECT-ENGINEER \
    "$(shell_turn "$engineer_init")" \
    "$(spawn_turn review-lead $'ARCHITECT-REVIEW-LEAD\nFuel: low.')" \
    "$(jq -cn --arg text "$long_report" '{text: $text, after: "ARCHITECT-REVIEW-REPORT"}')")"
  "$(agent ARCHITECT-REVIEW-LEAD \
    "$(shell_turn "$architect_review_init")" \
    "$(spawn_turn reviewer $'ARCHITECT-CODE\nFuel: low.')" \
    "$(spawn_turn tests-reviewer $'ARCHITECT-TESTS\nFuel: low.')" \
    "$(shell_turn "echo one-is-back" | jq -c '. + {after: "ARCHITECT-REPORT-CODE"}')" \
    '{"text": "READY ARCHITECT-REVIEW-REPORT", "after": "ARCHITECT-REPORT-TESTS"}')"
  "$(agent ARCHITECT-CODE \
    "$(meet_turn "$(meets code tests)")" \
    '{"text": "READY ARCHITECT-REPORT-CODE"}')"
  "$(agent ARCHITECT-TESTS \
    "$(meet_turn "$(meets tests code)")" \
    '{"text": "READY ARCHITECT-REPORT-TESTS"}')"
)

# ---- /engineer: three levels -------------------------------------------------

lead_init="state init --notes $work/engineer"
lead_review_init="state init --flow review --child --base main --notes $work/engineer-review --goal review"

engineer_chain=(
  "$(agent ENGINEER-LEAD \
    "$(shell_turn "$lead_init")" \
    "$(shell_turn "state record fuel.set low")" \
    "$(spawn_turn review-lead $'ENGINEER-REVIEW-LEAD\nFuel: low.')" \
    '{"text": "ENGINEER-DONE", "after": "ENGINEER-REVIEW-REPORT"}')"
  "$(agent ENGINEER-REVIEW-LEAD \
    "$(shell_turn "$lead_review_init")" \
    "$(spawn_turn reviewer $'ENGINEER-CODE\nFuel: low.')" \
    '{"text": "READY ENGINEER-REVIEW-REPORT", "after": "ENGINEER-REPORT-CODE"}')"
  "$(agent ENGINEER-CODE "$(shell_turn "echo reviewed")" '{"text": "READY ENGINEER-REPORT-CODE"}')"
)

# ---- A long session, and a PR review -----------------------------------------

# at <tokens>: a call the model makes when its context holds that many.
at() {
  shell_turn "echo at-$1" | jq -c --argjson tokens "$1" '. + {prompt_tokens: $tokens}'
}
limits=$(agent LIMITS-LEAD "$(at 299000)" "$(at 300000)" "$(at 449000)" "$(at 450000)" '{"text": "LIMITS-DONE"}')

pr_init="state init --flow review --base main --notes $work/pr --goal review"
pr_review=(
  "$(agent PR-LEAD \
    "$(shell_turn "$pr_init")" \
    "$(spawn_turn reviewer $'PR-CODE\nFuel: low.')" \
    '{"text": "PR-DONE", "after": "PR-REPORT-CODE"}')"
  "$(agent PR-CODE "$(shell_turn "echo reviewed")" '{"text": "READY PR-REPORT-CODE"}')"
)

# ---- The runs ----------------------------------------------------------------

write_script "${architect_chain[@]}" "${engineer_chain[@]}" "$limits" "${pr_review[@]}"
start_model "$work/script.json"

# starts <launcher> <project> <prompt> <answer>: the user gets the lead's answer,
# after what it said while it waited.
starts() {
  cd "$HOME/$2"
  launcher_run "$1" "$3"
  [ "$(tail -n 1 "$work/run.out")" = "$4" ] || fail "$3 answered: $(tail -c 1000 "$work/run.out")"
}
starts "$kategory" architect "/architect ARCHITECT-LEAD" ARCHITECT-DONE
starts "$kategory" engineer "/engineer ENGINEER-LEAD" ENGINEER-DONE
starts "$kategory" limits LIMITS-LEAD LIMITS-DONE
starts "$review" review PR-LEAD PR-DONE

# ---- Who was started, and what each handed back ------------------------------

# subagents <flavor's folder> <run>: the run's subagents in the order they were
# started, one line each: [role, [conversation it was bound to], [hand-back]].
subagents() {
  XDG_STATE_HOME=$1/xdg-state state dump "$2" | jq -sc '. as $events
    | .[] | select(.type == "span_started") | .seq as $span
    | def of($type): $events[] | select(.type == $type and .data.span == $span) | .data;
      [.data.agent_role, [of("span_bound").agent], [of("span_ended").handback]]'
}

# child <parent> <role> <brief> <hand-back>: the line of a subagent that agy
# started for this parent and that handed this back, whole and once.
child() {
  jq -cn --arg role "$2" --arg id "$(child_id "$1" "$3")" --arg report "$4" '[$role, [$id], [$report]]'
}

# recorded <flavor's folder> <parent> <its state init> <child>...: these and no others.
recorded() {
  local got want run
  run=$(run_id "$2" "$3")
  got=$(subagents "$1" "$run")
  want=$(printf '%s\n' "${@:4}")
  [ "$got" = "$want" ] || fail "$2's run $run holds these subagents: ${got:0:3000}"$'\n'"not: ${want:0:3000}"
}

recorded "$home" ARCHITECT-LEAD "$architect_init" \
  "$(child ARCHITECT-LEAD engineer $'ARCHITECT-ENGINEER\nFuel: low.' "$long_report")"
recorded "$home" ARCHITECT-ENGINEER "$engineer_init" \
  "$(child ARCHITECT-ENGINEER review-lead $'ARCHITECT-REVIEW-LEAD\nFuel: low.' "READY ARCHITECT-REVIEW-REPORT")"
recorded "$home" ARCHITECT-REVIEW-LEAD "$architect_review_init" \
  "$(child ARCHITECT-REVIEW-LEAD reviewer $'ARCHITECT-CODE\nFuel: low.' "READY ARCHITECT-REPORT-CODE")" \
  "$(child ARCHITECT-REVIEW-LEAD tests-reviewer $'ARCHITECT-TESTS\nFuel: low.' "READY ARCHITECT-REPORT-TESTS")"
gives ARCHITECT-CODE "$(meets code tests)" both-at-work
gives ARCHITECT-TESTS "$(meets tests code)" both-at-work

recorded "$home" ENGINEER-LEAD "$lead_init" \
  "$(child ENGINEER-LEAD review-lead $'ENGINEER-REVIEW-LEAD\nFuel: low.' "READY ENGINEER-REVIEW-REPORT")"
recorded "$home" ENGINEER-REVIEW-LEAD "$lead_review_init" \
  "$(child ENGINEER-REVIEW-LEAD reviewer $'ENGINEER-CODE\nFuel: low.' "READY ENGINEER-REPORT-CODE")"

recorded "$HOME/.antigravity-kategory-review" PR-LEAD "$pr_init" \
  "$(child PR-LEAD reviewer $'PR-CODE\nFuel: low.' "READY PR-REPORT-CODE")"

# ---- Every conversation had hooks --------------------------------------------

# hooked <flavor's folder> <conversations>: agy opened that many, and in each one
# a hook of ours answered, which env.sh asks of every command.
hooked() {
  local opened answered
  opened=$(ls "$1/state/brain")
  answered=$(ls "$1/xdg-state/kategory-antigravity/launches")
  [ "$(wc -l <<<"$opened")" = "$2" ] || fail "not $2 conversations in $1: $opened"
  [ "$opened" = "$answered" ] || fail "hooks answered in: $answered"$'\n'"not in all of: $opened"
}
hooked "$home" 9
hooked "$HOME/.antigravity-kategory-review" 2

# ---- The lead's context limits -----------------------------------------------

for quiet in 299000 449000; do
  said=$(result LIMITS-LEAD "echo at-$quiet")
  [[ $said != *"hand over now"* ]] || fail "the lead was told to stop at $quiet tokens: $said"
done
gives LIMITS-LEAD "echo at-300000" "Context 300k: hand over now, the hard stop is 450k."
gives LIMITS-LEAD "echo at-450000" "Context 450k, past the 450k hard stop: hand over now"

# ---- The skill, and the project's own rules ----------------------------------

# asked <match>: all these agents were sent.
asked() {
  agent_requests "$1" | jq -r '.system, (.contents[].parts[].text // empty)'
}
for skill in architect engineer; do
  got=$(asked "${skill^^}-LEAD")
  [[ $got == *"explicitly invoked the ($skill) skill"*"$config/kit/skills/$skill/SKILL.md"* ]] ||
    fail "/$skill did not give the lead its skill"
done

lead_got=$(asked ENGINEER-LEAD)
# A PR's own rules are not to be trusted: not in its review's lead or reviewer.
review_got=$(asked PR-)
for rule in PLANTED-CLAUDE-MD PLANTED-AGENTS-MD; do
  [[ $lead_got == *"$rule"* ]] || fail "the lead did not get $rule"
  [[ $review_got != *"$rule"* ]] || fail "the PR review got $rule"
done
