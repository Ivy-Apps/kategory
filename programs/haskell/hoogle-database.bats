#!/usr/bin/env bats
# shellcheck disable=SC2016 # a stub's body expands when the stub runs
# The hoogle database build, with hoogle stubbed to list the docs it is given.

load ../shell-check/test_helper.bash

setup() {
  script_on_path hoogle-database "$BATS_TEST_DIRNAME/hoogle-database.sh"
  stub hoogle 'echo "$*"; cd docs && for dir in *; do echo "$dir: $(cat "$dir/index")"; done'
  cd "$BATS_TEST_TMPDIR" || return
}

# The haddock directory $1, its index holding $2.
docs_at() {
  mkdir -p "$1"
  echo "$2" >"$1/index"
}

@test "GHC's packages but for its own internals, and each package named" {
  docs_at ghc-docs/base-4.20 base
  docs_at ghc-docs/ghc-9.10 internals
  docs_at ghc-docs/ghc-prim-0.12 internals
  docs_at ghc-docs/Cabal-syntax-3.12 internals
  docs_at ghc-docs/no-version nothing
  docs_at "aeson docs" aeson
  docs_at hspec-docs hspec
  run hoogle-database "$PWD/out.hoo" "$PWD/ghc-docs" aeson "$PWD/aeson docs" hspec "$PWD/hspec-docs"
  [ "$status" -eq 0 ]
  [ "$output" = "generate --database=$PWD/out.hoo --local=docs
aeson: aeson
base-4.20: base
hspec: hspec" ]
}

@test "a failed hoogle fails the build" {
  stub hoogle 'exit 3'
  mkdir -p ghc-docs/base-4.20
  run hoogle-database "$PWD/out.hoo" "$PWD/ghc-docs"
  [ "$status" -eq 3 ]
}
