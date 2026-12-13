#!/usr/bin/env bats
# shellcheck disable=SC2016 # a stub's body expands when the stub runs
# The cabal runners, with cabal and the linters stubbed to log their arguments.

load ../shell-check/test_helper.bash

setup() {
  # shellcheck source=programs/haskell/cabal.sh
  source "$BATS_TEST_DIRNAME/cabal.sh"
  cabal_file=state.cabal
  source_dirs=(src test)
  test_flags=(--seed=351)
  declare -gA bins=([STATE_BIN]=state)
  log=$BATS_TEST_TMPDIR/log
  export log
  for tool in cabal hlint fourmolu cabal-fmt; do
    stub "$tool" "echo \"$tool \$*\" >>\"\$log\"; [ \"\$1\" = list-bin ] && last=\${!#} && echo /built/\${last#exe:}; exit 0"
  done
}

# cabal as in setup, but `cabal test` also prints one hspec footer per suite:
# each argument is a suite's example count.
stub_suites() {
  local n footers=""
  for n in "$@"; do
    footers+="echo '$n examples, 0 failures'; "
  done
  stub cabal "echo \"cabal \$*\" >>\"\$log\"; last=\${!#}; [ \"\$1\" = list-bin ] && echo /built/\${last#exe:}; [ \"\$1\" != test ] || { $footers}; exit 0"
}

@test "a filtered test matches one pattern however many words" {
  stub_suites 1
  run_test State Table
  grep -qx -- 'cabal test -v1 --test-show-details=direct --test-option=--no-color --test-option=--format=failed-examples --test-option=--seed=351 --test-option=--match --test-option=State Table' "$log"
}

@test "a filtered test passes when one suite of two has a match" {
  stub_suites 0 2
  run run_test State
  [ "$status" -eq 0 ]
}

@test "a filtered test fails when no suite has a match" {
  stub_suites 0 0
  run run_test Nothing
  [ "$status" -eq 1 ]
  [[ "$output" == *"no example matches: Nothing"* ]]
}

@test "a filtered test fails when a matched example fails" {
  stub cabal 'last=${!#}; [ "$1" = list-bin ] && echo "/built/${last#exe:}"; [ "$1" != test ] || { echo "3 examples, 1 failure"; exit 1; }; exit 0'
  run run_test State
  [ "$status" -ne 0 ]
}

@test "a test sees each bin variable as the executable's built path" {
  stub cabal 'last=${!#}; [ "$1" = list-bin ] && echo "/built/${last#exe:}"; [ "$1" != test ] || echo "$STATE_BIN" >>"$log"; exit 0'
  run_test
  grep -qx /built/state "$log"
}

@test "lint runs every linter and fails when one fails" {
  stub hlint 'echo "hlint $*" >>"$log"; exit 1'
  run run_lint
  [ "$status" -eq 1 ]
  grep -q '^fourmolu -q --mode check src test$' "$log"
  grep -q '^cabal-fmt --check state.cabal$' "$log"
}

@test "the repl runs GHC through the heap-capped wrapper" {
  run run_repl "$BATS_TEST_TMPDIR/stamp"
  grep -q -- '^cabal repl .*--with-repl=ghc-capped' "$log"
}
