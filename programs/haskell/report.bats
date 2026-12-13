#!/usr/bin/env bats
# The report cap shared by the session client and the cabal runners.

load ../shell-check/test_helper.bash

setup() {
  # shellcheck source=programs/haskell/report.sh
  source "$BATS_TEST_DIRNAME/report.sh"
  max_report_lines=2
}

@test "a report within the cap prints whole, with no note" {
  run print_capped full.log < <(printf 'one\ntwo\n')
  [ "$status" -eq 0 ]
  [ "$output" = $'one\ntwo' ]
}

@test "a report over the cap prints its head and names the file holding all of it" {
  run print_capped full.log < <(printf 'one\ntwo\nthree\nfour\nfive\n')
  [ "$output" = $'one\ntwo\n[... 3 more lines, see full.log]' ]
}

@test "an empty report prints nothing" {
  # A file, not `run`: $output drops a trailing blank line.
  print_capped full.log </dev/null >"$BATS_TEST_TMPDIR/out"
  [ ! -s "$BATS_TEST_TMPDIR/out" ]
}
