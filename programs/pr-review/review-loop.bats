#!/usr/bin/env bats
# shellcheck disable=SC2312 # a masked failure fails the assertion around it
# review-loop's pure decision after each session, one case per way the
# report can leave the run; then the loop over a stub session and a stub
# `state` whose report reads the status the last session wrote.
# checks.opencode-headless drives the loop over a real run.

load ../shell-check/test_helper

setup() {
  # shellcheck source=programs/pr-review/review-loop.sh
  source "$BATS_TEST_DIRNAME/review-loop.sh"
  world=$BATS_TEST_TMPDIR
  # The session records its prompt, then leaves the run as the next line of
  # $world/runs says: the report's exit code and the run's status, if any.
  # The report reads what the last session left, from the store it was given.
  stub session "set -eu
printf '%s\n---\n' \"\$1\" >>'$world/prompts'
read -r code status < <(sed -n \"\$(grep -c -- --- '$world/prompts')p\" '$world/runs')
echo \"\$code\" >'$world/code'
if [ -n \"\$status\" ]; then jq -n --arg s \"\$status\" '{run: {id: \"r-1\", status: \$s}}'; else :; fi >'$world/report'
echo 'the session talks'"
  stub state "[ \"\$XDG_STATE_HOME\" = '$world/store' ] || exit 9
cat '$world/report'
exit \"\$(cat '$world/code')\""
}

# Runs the loop over the sessions $@, each `<report code> [<run status>]`.
loop() {
  printf '%s\n' "$@" >"$world/runs"
  run review_loop --store "$world/store" --pr https://github.com/o/r/pull/1 --fuel balanced \
    --init "state init --flow pr-review" --log "$world/log" -- session
}

sessions() {
  grep -c -- --- "$world/prompts"
}

@test "a finished run ends the loop, in any session" {
  [ "$(next_session 1 0 finished)" = finished ]
  [ "$(next_session 4 0 finished)" = finished ]
}

@test "an active run gets a fresh session while sessions remain" {
  [ "$(next_session 1 3 active)" = resume ]
  [ "$(next_session 3 3 active)" = resume ]
}

@test "an active run after the fourth session is given up" {
  [ "$(next_session 4 3 active)" = give-up ]
}

@test "a stopped run is never resumed" {
  [ "$(next_session 1 3 stopped)" = stopped ]
}

@test "a report with no run stored is missing" {
  [ "$(next_session 1 3 "")" = missing ]
}

@test "a report that failed, or a status its exit code rules out, is broken" {
  [ "$(next_session 1 1 "")" = broken ]
  [ "$(next_session 1 2 "")" = broken ]
  [ "$(next_session 1 0 active)" = broken ]
}

@test "a run handed over in session 1 resumes in a fresh session, by its id, and finishes" {
  loop "3 active" "0 finished"
  [ "$status" = 0 ]
  [ "$(sessions)" = 2 ]
  [ "$(cat "$world/prompts")" = "$(printf '%s\n' 'state init --flow pr-review' 'Fuel: balanced' --- \
    'state init --resume r-1' 'Fuel: balanced' ---)" ]
  grep -qF 'the session talks' "$world/log" || fail "the session's output is not in the log"
}

@test "a run still active after four sessions ends the loop with 0, after exactly four" {
  loop "3 active" "3 active" "3 active" "3 active" "0 finished"
  [ "$status" = 0 ]
  [ "$(sessions)" = 4 ]
  [[ $output == *"unfinished after 4 sessions"* ]]
}

@test "a stopped run ends the loop with 0, unresumed" {
  loop "3 stopped" "0 finished"
  [ "$status" = 0 ]
  [ "$(sessions)" = 1 ]
}

@test "no run stored after session 1 fails the loop, with no second session" {
  loop "3" "0 finished"
  [ "$status" = 1 ]
  [ "$(sessions)" = 1 ]
}

@test "a failing session is not the run's end: the report decides" {
  stub session "printf '%s\n---\n' \"\$1\" >>'$world/prompts'; echo 0 >'$world/code'
jq -n '{run: {id: \"r-1\", status: \"finished\"}}' >'$world/report'; exit 7"
  loop "0 finished"
  [ "$status" = 0 ]
  [[ $output == *"session 1 exited 7"* ]]
}

@test "no session command is a usage error" {
  run review_loop --store s --pr p --fuel f --init i --log l --
  [ "$status" = 2 ]
}
