#!/usr/bin/env bats
# shellcheck disable=SC2016 # a stub's body expands when the stub runs
# The repl's GHC wrapper, with ghc stubbed to print its arguments.

load ../shell-check/test_helper.bash

setup() {
  export startup_script="$BATS_TEST_DIRNAME/ghc-capped.ghci"
}

@test "ghc runs with its heap capped, parallel, the caller's arguments last" {
  stub ghc 'echo "$*"'
  run bash "$BATS_TEST_DIRNAME/ghc-capped.sh" --interactive -e 'main'
  [ "$status" -eq 0 ]
  [ "$output" = "+RTS -M12g -A64m -RTS -j -ghci-script $startup_script --interactive -e main" ]
}

@test "the prompt takes ghcid's own import qualified" {
  stub ghc 'while [ "$1" != -ghci-script ]; do shift; done; cat "$2"'
  run bash "$BATS_TEST_DIRNAME/ghc-capped.sh" --interactive
  [ "$status" -eq 0 ]
  [ "$output" = ':seti -Wno-prepositive-qualified-module -Wno-missing-export-lists' ]
}
