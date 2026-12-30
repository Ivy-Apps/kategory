#!/usr/bin/env bats
# shellcheck disable=SC2016 # a stub's body expands when the stub runs
# The repl's GHC wrapper, with ghc stubbed to print its arguments.

load ../shell-check/test_helper.bash

@test "ghc runs with its heap capped, parallel, the caller's arguments last" {
  # Reads the startup script, as GHC does: unread, the script's echo can fail
  # with "Broken pipe" on stderr, which `run` puts in $output.
  stub ghc 'cat "$7" >/dev/null; echo "$*"'
  run bash "$BATS_TEST_DIRNAME/ghc-capped.sh" --interactive -e 'main'
  [ "$status" -eq 0 ]
  [[ "$output" == '+RTS -M12g -A64m -RTS -j -ghci-script '*' --interactive -e main' ]]
}

@test "the prompt takes ghcid's own import qualified" {
  stub ghc 'while [ "$1" != -ghci-script ]; do shift; done; cat "$2"'
  run bash "$BATS_TEST_DIRNAME/ghc-capped.sh" --interactive
  [ "$status" -eq 0 ]
  [ "$output" = ':seti -Wno-prepositive-qualified-module -Wno-missing-export-lists' ]
}
