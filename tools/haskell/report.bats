#!/usr/bin/env bats
# shellcheck disable=SC2218 # bats runs a test once the whole file, its helpers too, is loaded
# The report cap and the refusal of unlisted modules, shared by the session
# client and the cabal runners.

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

@test "a package whose cabal file lists every source file is accepted" {
  package 'exposed-modules: A
  , B.C
main-is: Main.hs
description: any * word @ all' src/A.hs features/x/tests/B/C.hs app/Main.hs
  run refuse_unlisted state.cabal
  [ "$status" -eq 0 ]
  [ -z "$output" ]
}

@test "each unlisted file is named under the cabal file, a scratch file too" {
  package 'exposed-modules: A' src/A.hs src/B/CSpec.hs src/scratch.hs
  run refuse_unlisted state.cabal
  [ "$status" -eq 2 ]
  [[ "${lines[0]}" == 'state.cabal does not list these'* ]]
  [ "${lines[*]:2}" = 'src/B/CSpec.hs src/scratch.hs' ]
}

@test "a module named only in a cabal comment is refused" {
  package 'exposed-modules: A
  -- B
--B' src/A.hs src/B.hs
  run refuse_unlisted state.cabal
  [ "$status" -eq 2 ]
  [ "${lines[*]:2}" = src/B.hs ]
}

@test "modules split by a comma with no blank are both listed" {
  package 'other-modules: D,E' src/D.hs src/E.hs
  run refuse_unlisted state.cabal
  [ "$status" -eq 0 ]
}

@test "a bare .hs in the cabal file's prose lists nothing and stops nothing" {
  package 'exposed-modules: A
description: a .hs file' src/A.hs src/B.hs
  run refuse_unlisted state.cabal
  [ "$status" -eq 2 ]
  [ "${lines[*]:2}" = src/B.hs ]
}

@test "a source file named just .hs is unlisted" {
  package 'exposed-modules: A' src/A.hs src/.hs
  run refuse_unlisted state.cabal
  [ "$status" -eq 2 ]
  [ "${lines[*]:2}" = src/.hs ]
}

# A package in the test's directory: a state.cabal holding $1 and each source
# file after it.
package() {
  cd "$BATS_TEST_TMPDIR" || return
  source_dirs=(app features src)
  echo "$1" >state.cabal
  shift
  local file
  for file in "$@"; do
    mkdir -p "${file%/*}"
    touch "$file"
  done
}
