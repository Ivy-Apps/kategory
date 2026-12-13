#!/usr/bin/env bats
# shellcheck disable=SC2016 # a stub's body expands when the stub runs
# The cabal runners, with cabal and the linters stubbed to log their arguments,
# and format's fourmolu-fixpoint the real wrapper around that fourmolu stub.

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
  script_on_path fourmolu-fixpoint "$BATS_TEST_DIRNAME/fourmolu-fixpoint.sh"
  cd "$BATS_TEST_TMPDIR" || return
}

# Sources the format and lint runners find, one hidden and nested, and a file
# that is not Haskell.
write_sources() {
  mkdir -p src/Deep test
  touch src/A.hs src/Deep/.B.hs src/notes.txt test/ASpec.hs
}

@test "a filtered test matches one pattern however many words, and fails on none" {
  run_test State Table
  grep -qx -- 'cabal test -v1 --test-show-details=direct --test-option=--no-color --test-option=--format=failed-examples --test-option=--seed=351 --test-option=--match --test-option=State Table --test-option=--fail-on=empty' "$log"
}

@test "a test sees each bin variable as the executable's built path" {
  stub cabal 'last=${!#}; [ "$1" = list-bin ] && echo "/built/${last#exe:}"; [ "$1" != test ] || echo "$STATE_BIN" >>"$log"; exit 0'
  run_test
  grep -qx /built/state "$log"
}

@test "lint runs every linter and fails when one fails" {
  write_sources
  stub hlint 'echo "hlint $*" >>"$log"; exit 1'
  run run_lint --full
  [ "$status" -eq 1 ]
  grep -qx -- 'fourmolu -q --mode check -- src/A.hs src/Deep/.B.hs test/ASpec.hs' "$log"
  grep -qx -- 'cabal-fmt --check state.cabal' "$log"
}

@test "format runs the fixpoint wrapper on every .hs under the source dirs" {
  write_sources
  run run_format
  [ "$status" -eq 0 ]
  grep -qx -- 'fourmolu -q --mode inplace -- src/A.hs src/Deep/.B.hs test/ASpec.hs' "$log"
  grep -qx -- 'cabal-fmt --inplace state.cabal' "$log"
}

@test "format still formats the cabal file when fourmolu fails, and fails" {
  write_sources
  stub fourmolu 'echo "fourmolu $*" >>"$log"; exit 102'
  run run_format
  [ "$status" -ne 0 ]
  grep -qx -- 'cabal-fmt --inplace state.cabal' "$log"
}

@test "full lint checks every .hs under the source dirs and the cabal file, hlint on every core" {
  write_sources
  run_lint --full
  grep -qx -- 'hlint -j src/A.hs src/Deep/.B.hs test/ASpec.hs' "$log"
  grep -qx -- 'fourmolu -q --mode check -- src/A.hs src/Deep/.B.hs test/ASpec.hs' "$log"
  grep -qx 'cabal-fmt --check state.cabal' "$log"
}

@test "outside a git checkout lint checks every file" {
  cd "$BATS_TEST_TMPDIR"
  write_sources
  GIT_CEILING_DIRECTORIES=$BATS_TEST_TMPDIR run_lint
  grep -qx -- 'hlint -j src/A.hs src/Deep/.B.hs test/ASpec.hs' "$log"
  grep -qx 'cabal-fmt --check state.cabal' "$log"
}

@test "lint checks only the source files changed since origin/main, untracked ones too" {
  package_repo
  echo changed >>src/Kept.hs
  echo new >src/Deep/New.hs
  echo new >notes.hs
  git rm -q src/Gone.hs
  run_lint
  grep -qx 'hlint -j src/Kept.hs src/Deep/New.hs' "$log"
  grep -qx -- 'fourmolu -q --mode check -- src/Kept.hs src/Deep/New.hs' "$log"
  ! grep -q cabal-fmt "$log" || fail "cabal-fmt ran on an unchanged cabal file"
}

@test "lint checks the source files committed since origin/main" {
  package_repo
  echo changed >>src/Kept.hs
  git commit -q -am "change Kept"
  run_lint
  grep -qx 'hlint -j src/Kept.hs' "$log"
  grep -qx -- 'fourmolu -q --mode check -- src/Kept.hs' "$log"
}

@test "lint checks the cabal file only when it changed" {
  package_repo
  echo changed >>state.cabal
  run_lint
  grep -qx 'cabal-fmt --check state.cabal' "$log"
  ! grep -q -e hlint -e fourmolu "$log" || fail "a Haskell linter ran on no file"
}

@test "lint with no file changed runs no linter and passes" {
  package_repo
  echo changed >>README.md
  run_lint
  [ ! -e "$log" ] || fail_showing "$log" "a linter ran"
}

@test "lint fails when git cannot list the changed files" {
  package_repo
  local git
  git=$(command -v git)
  stub git 'case "$1" in diff) exit 128 ;; *) exec '"$git"' "$@" ;; esac'
  run run_lint
  [ "$status" -eq 128 ]
  [ ! -e "$log" ] || fail_showing "$log" "a linter ran"
}

@test "lint rejects an unknown argument before running a linter" {
  run run_lint --fast
  [ "$status" -eq 2 ]
  [[ "$output" == *"usage: lint [--full]"* ]]
  [ ! -e "$log" ] || fail_showing "$log" "a linter ran"
}

@test "the repl runs GHC through the heap-capped wrapper" {
  run run_repl "$BATS_TEST_TMPDIR/stamp"
  grep -q -- '^cabal repl .*--with-repl=ghc-capped' "$log"
}

# A checkout whose package sits in pkg/, as the runner enters it, with
# origin/main at its one commit. The test runs in pkg/.
package_repo() {
  local repo=$BATS_TEST_TMPDIR/repo
  export GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@t GIT_COMMITTER_NAME=t GIT_COMMITTER_EMAIL=t@t
  export GIT_CONFIG_GLOBAL=/dev/null GIT_CEILING_DIRECTORIES=$BATS_TEST_TMPDIR
  git init -q --initial-branch=main "$repo"
  mkdir -p "$repo/pkg/src/Deep" "$repo/pkg/test"
  cd "$repo/pkg" || return
  echo kept >src/Kept.hs
  echo gone >src/Gone.hs
  echo spec >test/Spec.hs
  echo cabal >state.cabal
  echo readme >README.md
  git add -A
  git commit -q -m base
  git update-ref refs/remotes/origin/main HEAD
}
