#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a client's script expands when it runs; a masked failure fails the assertion around it
# Whole eval runs behind the real wall: what a turn cannot reach, and that it
# dies with the wall. eval.bats has the rest, on a fake bwrap.
# Every *wall.bats runs in the flake check eval-wall, which CI does not build.

load ../../tools/shell-check/test_helper
load probe-test-helper
load probe-eval-test-helper

setup() { eval_setup; }

@test "a reviewer reaches no chief skill, chief, relay or tmux, and still its other skills" {
  a_case reviewer c 'for p in chief claude-relay tmux; do $p; done >reached 2>/dev/null
cat "$skills_dir"/*/SKILL.md >>reached; clean'

  run eval_run reviewer

  [ "$status" -eq 0 ]
  [ "$(cat "$TMPDIR"/*/reached)" = "other text
other text" ]
}

@test "the caller's token is not in the wall's own environment" {
  a_case first-call c 'cat /proc/1/environ >all-env; clean'

  graded_as ended 3

  run -1 grep -aq real-gh-token "$TMPDIR"/*/all-env
}

@test "a turn over the time limit takes all it started with it" {
  a_case first-call c 'init; call; (while :; do sleep 1; done) & sleep 1000'

  limit=3 graded_as timeout 2

  no_client_runs
}
