#!/usr/bin/env bats
# shellcheck disable=SC2016 # a stub's body expands when the stub runs
# The fourmolu fixpoint wrapper, against the real fourmolu. The fixtures live
# here as heredocs: the sandbox drops sibling files, and treefmt would format a
# fixture `.hs`. fourmolu finds the fourmolu.yaml beside them.

load ../shell-check/test_helper.bash

setup() {
  script_on_path fourmolu-fixpoint "$BATS_TEST_DIRNAME/fourmolu-fixpoint.sh"
  cd "$BATS_TEST_TMPDIR" || return
  echo 'column-limit: 80' >fourmolu.yaml
}

# fourmolu 0.19.0.1 at 80 columns needs two passes on it: the first moves the
# string to its own line, the second moves the `$ do` after it.
write_repro() {
  cat >"$1" <<'EOF'
module ReproSpec (spec) where

import Test.Hspec

spec :: Spec
spec = describe "Repro" $ do
    it "keeps the hand-back line when the worker reports a gap and a long reason here" $ do
        let x = 1 :: Int
        x `shouldBe` 1
EOF
}

write_clean() {
  cat >"$1" <<'EOF'
module Clean (x) where

x :: Int
x = 1
EOF
}

@test "the fixture still needs a second fourmolu pass" {
  write_repro Repro.hs
  fourmolu -q --mode inplace -- Repro.hs
  run fourmolu -q --mode check -- Repro.hs
  [ "$status" -ne 0 ] || fail "one fourmolu pass now settles the fixture: the wrapper may be unneeded"
}

@test "one run reaches a file fourmolu's check accepts, and a second changes nothing" {
  write_repro Repro.hs
  fourmolu-fixpoint Repro.hs
  fourmolu -q --mode check -- Repro.hs
  cp Repro.hs once.hs
  fourmolu-fixpoint Repro.hs
  cmp once.hs Repro.hs
}

@test "a formatted file keeps its bytes and its mtime" {
  write_clean Clean.hs
  cp Clean.hs before.hs
  touch -d '2000-01-01 00:00:00' Clean.hs
  stamp=$(stat -c %y Clean.hs)
  run fourmolu-fixpoint Clean.hs
  [ "$status" -eq 0 ]
  cmp before.hs Clean.hs
  run stat -c %y Clean.hs
  [ "$output" = "$stamp" ]
}

@test "a file still changing after two passes fails by name, and the rest are formatted" {
  # Changes loop.hs on every pass, any other file once.
  stub fourmolu 'mode=$3; shift 4; echo "$mode" >>calls
    for file; do
      case $mode/$file in
        inplace/loop.hs) echo "-- again" >>"$file" ;;
        inplace/*) grep -q formatted "$file" || echo "-- formatted" >>"$file" ;;
        check/loop.hs) exit 100 ;;
      esac
    done'
  write_clean loop.hs
  write_clean other.hs
  run --separate-stderr fourmolu-fixpoint loop.hs other.hs
  [ "$status" -ne 0 ]
  [ "$stderr" = 'fourmolu-fixpoint: no fixpoint after 2 passes: loop.hs' ]
  grep -qx -- '-- formatted' other.hs
  run grep -cx inplace calls
  [ "$output" -eq 2 ]
}

@test "a file fourmolu cannot parse fails with its message, and the rest are formatted" {
  printf 'module Bad where\n\nx = (\n' >Bad.hs
  cp Bad.hs before.hs
  write_repro Repro.hs
  run --separate-stderr fourmolu-fixpoint Bad.hs Repro.hs
  [ "$status" -ne 0 ]
  [[ "$stderr" == *"Bad.hs:"*"parse error"* ]]
  cmp before.hs Bad.hs
  fourmolu -q --mode check -- Repro.hs
}

@test "no files is nothing to do" {
  run fourmolu-fixpoint
  [ "$status" -eq 0 ]
  [ -z "$output" ]
}
