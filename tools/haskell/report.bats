#!/usr/bin/env bats
# The report cap shared by the session client and the cabal runners.

load ../shell-check/test_helper.bash

setup() {
  # shellcheck source=tools/haskell/report.sh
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

@test "a long report over the cap prints its last lines too, within the cap" {
  max_report_lines=20
  run print_capped full.log < <(printf '%s\n' {1..25})
  [ "${lines[*]}" = '1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 [... 5 more lines, see full.log] 25' ]
}

@test "an empty report prints nothing" {
  # A file, not `run`: $output drops a trailing blank line.
  print_capped full.log </dev/null >"$BATS_TEST_TMPDIR/out"
  [ ! -s "$BATS_TEST_TMPDIR/out" ]
}
