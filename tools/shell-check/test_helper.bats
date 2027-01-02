#!/usr/bin/env bats
# The shared helper's own behavior. eval.bats covers a process whose TERM trap
# cleans up before it ends.

load test_helper

@test "a background process that ignores TERM is ended, quietly" {
  # It gives up by itself after 15 s, so a stop that only waits fails and never hangs.
  ignores_term() {
    trap "" TERM
    touch "$BATS_TEST_TMPDIR/started"
    read -rt 15 <>"$BATS_TEST_TMPDIR/fifo" || touch "$BATS_TEST_TMPDIR/outlived"
  }
  mkfifo "$BATS_TEST_TMPDIR/fifo"
  in_background ignores_term
  local pid=$!
  wait_for "$BATS_TEST_TMPDIR/started"

  stop_background 2>"$BATS_TEST_TMPDIR/stderr"

  dead "$pid" || fail "it still runs"
  [ ! -e "$BATS_TEST_TMPDIR/outlived" ] || fail "it ended by itself"
  [ ! -s "$BATS_TEST_TMPDIR/stderr" ] || fail_showing "$BATS_TEST_TMPDIR/stderr" "it was not quiet"
}
