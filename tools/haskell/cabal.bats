#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2218 # a stub's body expands when the stub runs, and bats runs a test once the whole file, its helpers too, is loaded
# The cabal runners, with cabal and the linters stubbed to log their arguments,
# and format's fourmolu-fixpoint the real wrapper around that fourmolu stub.

load ../shell-check/test_helper.bash

setup() {
  # shellcheck source=tools/haskell/report.sh
  source "$BATS_TEST_DIRNAME/report.sh"
  # shellcheck source=tools/haskell/cabal.sh
  source "$BATS_TEST_DIRNAME/cabal.sh"
  # Outside any checkout, so no build seeds from this repository's worktrees.
  cd "$BATS_TEST_TMPDIR" || exit
  export GIT_CEILING_DIRECTORIES=$BATS_TEST_TMPDIR TMPDIR=$BATS_TEST_TMPDIR
  cabal_file=state.cabal
  source_dirs=(src test)
  hlint_flags=(--hint=/hlint.yaml -XGHC2024)
  typos_config=/typos.toml
  components=(state:test:state-test state:lib:state state:lib:facts-gaps state:exe:state)
  test_flags=(--seed=351)
  failure_report=dist-newstyle/hspec-failures
  declare -gA bins=([STATE_BIN]=state)
  log=$BATS_TEST_TMPDIR/log
  export log
  for tool in cabal hlint fourmolu cabal-fmt typos; do
    stub "$tool" "echo \"$tool \$*\" >>\"\$log\"; [ \"\$1\" = list-bin ] && last=\${!#} && echo /built/\${last#exe:}; exit 0"
  done
  script_on_path fourmolu-fixpoint "$BATS_TEST_DIRNAME/fourmolu-fixpoint.sh"
  stub ghc 'echo 9.10.3'
  # As the real one, it fails on a unit the database lacks.
  stub ghc-pkg '[ "$2 $3 $4" = "unregister --force --unit-id" ] || exit 2
    for unit in "${@:5}"; do rm "${1#--package-db=}/$unit.conf" || exit 1; done'
  cd "$BATS_TEST_TMPDIR" || return
  touch state.cabal
}

# Sources the format and lint runners find, one hidden and nested, and a file
# that is not Haskell.
write_sources() {
  mkdir -p src/Deep test
  touch src/A.hs src/Deep/.B.hs src/notes.txt test/ASpec.hs
}

@test "a filtered test matches one pattern however many words, in its suite, and fails on none" {
  run_test state-e2e State Table
  grep -qx -- 'cabal test -v1 state-e2e --test-show-details=direct --test-option=--no-color --test-option=--format=failed-examples --test-option=--seed=351 --test-option=--match --test-option=State Table --test-option=--fail-on=empty' "$log"
}

@test "an unfiltered test runs only the suite it names, with no empty check" {
  run_test state-test
  grep -qx -- 'cabal test -v1 state-test --test-show-details=direct --test-option=--no-color --test-option=--format=failed-examples --test-option=--seed=351' "$log"
}

@test "a unit suite's test builds only that suite, no other component" {
  run_test state-test
  run cat "$log"
  [ "$output" = 'cabal test -v1 state-test --test-show-details=direct --test-option=--no-color --test-option=--format=failed-examples --test-option=--seed=351' ]
}

@test "a suite that runs the executables builds every component before it" {
  run_test_bins state-e2e
  local first
  read -r first <"$log"
  [ "$first" = 'cabal build -v1 all' ]
  grep -q '^cabal test -v1 state-e2e ' "$log"
}

@test "a suite that runs the executables sees each bin variable as its built path" {
  stub cabal 'last=${!#}; [ "$1" = list-bin ] && echo "/built/${last#exe:}"; [ "$1" != test ] || echo "$STATE_BIN" >>"$log"; exit 0'
  run_test_bins state-e2e
  grep -qx /built/state "$log"
}

@test "a test runner refuses a spec the cabal file does not list, before it seeds or builds" {
  package_repo
  warm_dist . warm '-1 minute'
  worktree fresh
  cd "$BATS_TEST_TMPDIR/fresh/pkg"
  local runner
  for runner in run_test run_test_bins; do
    run "$runner" unit-test
    [ "$status" -eq 2 ]
    [ "${lines[-1]}" = test/Spec.hs ]
    [ ! -e dist-newstyle ]
    [ ! -e "$log" ] || fail_showing "$log" "a build ran"
  done
}

@test "coverage refuses a spec the cabal file does not list, before it builds" {
  write_sources
  run run_coverage unit-test
  [ "$status" -eq 2 ]
  [ "${lines[-1]}" = test/ASpec.hs ]
  [ ! -e "$log" ] || fail_showing "$log" "a build ran"
}

@test "coverage runs the examples the pattern selects, built in its own dir" {
  coverage_world
  run_coverage unit-test State Table
  grep -qx -- 'cabal build -v1 --builddir=dist-coverage --enable-coverage -O0 unit-test' "$log"
  grep -qx -- 'suite --no-color --format=failed-examples --seed=351 --match State Table --fail-on=empty' "$log"
  [ ! -e dist-newstyle ]
}

@test "coverage prints hpc's report of the libraries, no test module, and lists the code no example ran" {
  coverage_world
  run run_coverage unit-test
  [ "$status" -eq 0 ]
  local lib=dist-coverage/build/l/run/vanilla/mix testlib=dist-coverage/build/l/testlib/vanilla/mix
  local tests=dist-coverage/build/l/store-tests/vanilla/mix
  local suite=dist-coverage/build/t/unit-test/vanilla/mix
  local flags="--hpcdir=$lib --hpcdir=$tests --hpcdir=$testlib --hpcdir=$suite --include=State.Run"
  [[ "$output" == *"hpc report dist-coverage/unit.tix --per-module $flags"* ]]
  [ "${lines[-1]}" = "code no example ran: $PWD/dist-coverage/unrun.txt" ]
  [ "$(<dist-coverage/unrun.txt)" = "hpc draft dist-coverage/unit.tix --srcdir=. $flags" ]
}

@test "coverage counts only its own run" {
  coverage_world
  mkdir dist-coverage
  echo old >dist-coverage/unit.tix
  run_coverage unit-test
  [ "$(<dist-coverage/unit.tix)" = ran ]
}

@test "coverage of a red suite prints the report, then fails" {
  coverage_world
  stub suite 'echo ran >>"$HPCTIXFILE"; echo "1 example, 1 failure"; exit 3'
  run run_coverage unit-test
  [ "$status" -eq 3 ]
  [[ "$output" == *"1 example, 1 failure"*"hpc report "* ]]
  [ "${lines[-1]}" = 'the suite failed: its log is above the report' ]
}

@test "lint runs every linter and fails when one fails" {
  write_sources
  stub hlint 'echo "hlint $*" >>"$log"; exit 1'
  run run_lint --full
  [ "$status" -eq 1 ]
  grep -qx -- 'fourmolu -q --mode check -- src/A.hs src/Deep/.B.hs test/ASpec.hs' "$log"
  grep -qx -- 'cabal-fmt --check state.cabal' "$log"
}

@test "lint fails on a typo, and still runs the other linters" {
  write_sources
  stub typos 'echo "error: a typo"; exit 2'
  run run_lint --full
  [ "$status" -eq 1 ]
  [[ "$output" == *"error: a typo"* ]]
  grep -q '^hlint ' "$log"
  grep -q '^fourmolu ' "$log"
  grep -q '^cabal-fmt ' "$log"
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

@test "full lint checks every .hs under the source dirs and the cabal file, typos in both, hlint on every core" {
  write_sources
  run_lint --full
  grep -qx -- 'hlint -j --hint=/hlint.yaml -XGHC2024 src/A.hs src/Deep/.B.hs test/ASpec.hs' "$log"
  grep -qx -- 'fourmolu -q --mode check -- src/A.hs src/Deep/.B.hs test/ASpec.hs' "$log"
  grep -qx 'cabal-fmt --check state.cabal' "$log"
  grep -qx -- 'typos --config /typos.toml src/A.hs src/Deep/.B.hs test/ASpec.hs state.cabal' "$log"
}

@test "outside a git checkout lint checks every file" {
  write_sources
  run_lint
  grep -qx -- 'hlint -j --hint=/hlint.yaml -XGHC2024 src/A.hs src/Deep/.B.hs test/ASpec.hs' "$log"
  grep -qx 'cabal-fmt --check state.cabal' "$log"
}

@test "lint checks only the source files changed since origin/main, untracked ones too" {
  package_repo
  echo changed >>src/Kept.hs
  echo new >src/Deep/New.hs
  echo new >notes.hs
  git rm -q src/Gone.hs
  run_lint
  grep -qx 'hlint -j --hint=/hlint.yaml -XGHC2024 src/Kept.hs src/Deep/New.hs' "$log"
  grep -qx -- 'fourmolu -q --mode check -- src/Kept.hs src/Deep/New.hs' "$log"
  ! grep -q cabal-fmt "$log" || fail "cabal-fmt ran on an unchanged cabal file"
}

@test "lint checks the source files committed since origin/main" {
  package_repo
  echo changed >>src/Kept.hs
  git commit -q -am "change Kept"
  run_lint
  grep -qx 'hlint -j --hint=/hlint.yaml -XGHC2024 src/Kept.hs' "$log"
  grep -qx -- 'fourmolu -q --mode check -- src/Kept.hs' "$log"
}

@test "lint with a base checks only the files changed since that branch, untracked ones too" {
  package_repo
  echo sibling >>src/Kept.hs
  git commit -q -am "a sibling's change"
  git update-ref refs/remotes/origin/epic/x HEAD
  echo changed >>test/Spec.hs
  git commit -q -am "my change"
  echo mine >src/Deep/New.hs
  run_lint origin/epic/x
  grep -qx 'hlint -j --hint=/hlint.yaml -XGHC2024 test/Spec.hs src/Deep/New.hs' "$log"
}

@test "lint with a base and no file changed since it says so, and passes" {
  package_repo
  run run_lint origin/main
  [ "$status" -eq 0 ]
  [ "$output" = 'lint: no file to lint since origin/main' ]
  [ ! -e "$log" ] || fail_showing "$log" "a linter ran"
}

@test "lint fails on a base git does not know, before running a linter" {
  package_repo
  echo changed >>src/Kept.hs
  run run_lint origin/epic/nope
  [ "$status" -eq 128 ]
  [[ "${lines[-1]}" == 'lint: no merge-base with origin/epic/nope'* ]]
  [ ! -e "$log" ] || fail_showing "$log" "a linter ran"
}

@test "lint fails on a base that shares no commit, before running a linter" {
  package_repo
  local apart
  apart=$(git commit-tree -m apart 'HEAD^{tree}')
  git update-ref refs/remotes/origin/apart "$apart"
  echo changed >>src/Kept.hs
  run run_lint origin/apart
  [ "$status" -eq 1 ]
  [[ "${lines[-1]}" == 'lint: no merge-base with origin/apart'* ]]
  [ ! -e "$log" ] || fail_showing "$log" "a linter ran"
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
  [[ "$output" == *"usage: lint [--full | <base>]"* ]]
  [ ! -e "$log" ] || fail_showing "$log" "a linter ran"
}

@test "the repl runs GHC through the heap-capped wrapper" {
  run run_repl "$BATS_TEST_TMPDIR/stamp"
  grep -q -- '^cabal repl .*--with-repl=ghc-capped' "$log"
}

@test "the repl removes the units of libraries the package no longer lists, and only those" {
  local db=dist-newstyle/packagedb/ghc-9.10.3
  registered_units "$db" state-0.1-inplace state-0.1-inplace-facts-gaps state-0.1-inplace-facts state-0.1-inplace-facts-usage
  (run_repl "$BATS_TEST_TMPDIR/stamp")
  LC_ALL=C run ls "$db"
  [ "$output" = $'state-0.1-inplace-facts-gaps.conf\nstate-0.1-inplace.conf' ]
}

@test "the repl with no package database removes nothing and says nothing" {
  run run_repl "$BATS_TEST_TMPDIR/stamp"
  [ "$status" -eq 0 ]
  [ -z "$output" ]
}

@test "the repl still starts when a stale unit cannot be removed, and names it" {
  registered_units dist-newstyle/packagedb/ghc-9.10.3 state-0.1-inplace-facts-usage
  stub ghc-pkg 'exit 1'
  # No `run`: it turns off the `set -e` the runner has.
  (run_repl "$BATS_TEST_TMPDIR/stamp") 2>err
  [ "$(<err)" = 'dist-newstyle: could not remove the stale units: state-0.1-inplace-facts-usage' ]
  grep -q '^cabal repl ' "$log"
}

@test "a fresh worktree's build seeds dist-newstyle from the newest warm sibling" {
  package_repo
  # git lists the main checkout first: newest there catches a last-wins pick.
  warm_dist . new '-1 minute'
  worktree older
  warm_dist "$BATS_TEST_TMPDIR/older/pkg" old '-2 minutes'
  worktree fresh
  cd "$BATS_TEST_TMPDIR/fresh/pkg"
  run run_build
  [ "$status" -eq 0 ]
  grep -qx new dist-newstyle/build/which
  [[ "$output" == *"dist-newstyle: seeded from $BATS_TEST_TMPDIR/repo/pkg/dist-newstyle;"* ]]
  ! compgen -G '.dist-seed.*' || fail "the seed left its temp dir"
  grep -qx 'cabal build -v1 all' "$log"
}

@test "a seeded dist-newstyle leaves the sibling's failure report behind" {
  package_repo
  warm_dist . warm '-1 minute'
  echo report >dist-newstyle/hspec-failures
  worktree fresh
  cd "$BATS_TEST_TMPDIR/fresh/pkg"
  run run_build
  [ "$status" -eq 0 ]
  grep -qx warm dist-newstyle/build/which
  [ ! -e dist-newstyle/hspec-failures ]
}

@test "the repl seeds too, from a warm sibling over a newer one with no object file" {
  package_repo
  warm_dist . warm '-2 minutes'
  worktree repl-only
  mkdir -p "$BATS_TEST_TMPDIR/repl-only/pkg/dist-newstyle/cache"
  worktree fresh
  cd "$BATS_TEST_TMPDIR/fresh/pkg"
  run run_repl "$BATS_TEST_TMPDIR/stamp"
  grep -qx warm dist-newstyle/build/which
}

@test "with no warm sibling the build runs cold" {
  package_repo
  worktree fresh
  cd "$BATS_TEST_TMPDIR/fresh/pkg"
  run run_build
  [ "$status" -eq 0 ]
  [ ! -e dist-newstyle ]
  [[ "$output" != *seed* ]]
  grep -qx 'cabal build -v1 all' "$log"
}

@test "an existing dist-newstyle is never seeded" {
  package_repo
  worktree warm
  warm_dist "$BATS_TEST_TMPDIR/warm/pkg" warm now
  mkdir -p dist-newstyle/build
  echo mine >dist-newstyle/build/which
  run_build
  grep -qx mine dist-newstyle/build/which
}

@test "a failed seed prints its cause, leaves nothing and builds cold" {
  package_repo
  worktree warm
  warm_dist "$BATS_TEST_TMPDIR/warm/pkg" warm now
  stub cp 'echo "cp: No space left on device" >&2; exit 1'
  run run_build
  [ "$status" -eq 0 ]
  [[ "$output" == *"dist-newstyle: no seed from $BATS_TEST_TMPDIR/warm/pkg/dist-newstyle, building cold: cp: No space left on device"* ]]
  [ ! -e dist-newstyle ]
  ! compgen -G '.dist-seed.*' || fail "the seed left its temp dir"
  grep -qx 'cabal build -v1 all' "$log"
}

@test "a failed run prints its log's path first, then the failing lines without progress" {
  stub failing 'printf "[ 1 of 12] Compiling A\n[10 of 12] Compiling B\n"; printf "src/B.hs:1:1: error\n  bad\n" >&2; exit 3'
  run run_logged failing
  [ "$status" -eq 3 ]
  [[ "${lines[0]}" == "log: $BATS_TEST_TMPDIR/"* ]]
  [ "${lines[*]:1}" = 'src/B.hs:1:1: error   bad' ]
  grep -qx '\[10 of 12\] Compiling B' "${lines[0]#log: }"
}

@test "a failed run prints its error and its total without cabal's configure lines" {
  stub failing 'cat "$BATS_TEST_TMPDIR/full"; exit 1'
  cat >full <<'LOG'
Resolving dependencies...
Build profile: -w ghc-9.10.3 -O1
In order, the following will be built (use -v for more details):
 - state-0.1 (lib:facts-gaps) (configuration changed)
 - state-0.1 (test:state-test) (first run)
Configuring library 'facts-gaps' for state-0.1...
Preprocessing library 'facts-gaps' for state-0.1...
Building library for state-0.1...
Building test suite 'state-test' for state-0.1...
Building the index failed
 - a list item of a failure
src/A.hs:1:1: error
3 examples, 1 failure
LOG
  run run_logged failing
  [ "$status" -eq 1 ]
  [ "${lines[*]:1}" = 'Building the index failed  - a list item of a failure src/A.hs:1:1: error 3 examples, 1 failure' ]
}

@test "a failed run cut at the cap names its full log" {
  max_report_lines=1
  stub failing 'printf "error one\nerror two\n"; exit 1'
  run run_logged failing
  [ "${lines[2]}" = "[... 1 more lines, see ${lines[0]#log: }]" ]
}

@test "a passing run prints its log's last lines, the summary among them" {
  stub passing 'seq 12; echo "3 examples, 0 failures"'
  run run_logged passing
  [ "$status" -eq 0 ]
  [ "${#lines[@]}" -eq 11 ]
  [ "${lines[1]}" = 4 ]
  [ "${lines[10]}" = '3 examples, 0 failures' ]
}

@test "a failed build prints cabal's error from its log" {
  stub cabal 'echo "src/A.hs:1:1: error"; exit 1'
  run run_build
  [ "$status" -eq 1 ]
  [[ "${lines[0]}" == "log: "* ]]
  [ "${lines[1]}" = 'src/A.hs:1:1: error' ]
}

@test "a failed build stops the test run before the suite" {
  stub cabal 'echo "cabal $*" >>"$log"; [ "$1" != build ]'
  run run_test_bins state-e2e
  [ "$status" -eq 1 ]
  ! grep -q '^cabal test' "$log" || fail "the suite ran after a failed build"
}

@test "accept moves an output newer than its golden over it" {
  golden_pair test/golden/usage/state.txt '-1 minute' now
  run run_accept
  [ "$status" -eq 0 ]
  grep -qx actual test/golden/usage/state.txt
  [ ! -e test/golden/usage/state.txt.actual ]
  [ -z "$output" ]
}

@test "accept deletes an output older than its golden and keeps the golden" {
  golden_pair test/golden/a.txt now '-1 minute'
  run_accept
  grep -qx golden test/golden/a.txt
  [ ! -e test/golden/a.txt.actual ]
}

@test "accept brings back a deleted golden and says to check and git add it" {
  mkdir -p test/golden
  echo actual >test/golden/a.txt.actual
  run run_accept
  [ "$status" -eq 0 ]
  grep -qx actual test/golden/a.txt
  [ "$output" = 'check this golden should exist, then git add it: test/golden/a.txt' ]
}

@test "accept finds the goldens of a package that keeps them in golden/, not test/" {
  golden_pair golden/usage/state.txt '-1 minute' now
  run_accept
  grep -qx actual golden/usage/state.txt
  [ ! -e golden/usage/state.txt.actual ]
}

@test "accept finds a feature's own goldens, in its testlib" {
  golden_pair features/flows/upgrader/testlib/golden/a.txt '-1 minute' now
  run_accept
  grep -qx actual features/flows/upgrader/testlib/golden/a.txt
  [ ! -e features/flows/upgrader/testlib/golden/a.txt.actual ]
}

@test "accept with no output to accept changes nothing and passes" {
  mkdir -p test/golden
  echo golden >test/golden/a.txt
  run run_accept
  [ "$status" -eq 0 ]
  grep -qx golden test/golden/a.txt
}

# A cabal whose coverage build leaves the mix files of a library, its testlib,
# its specs' library and the suite, a suite that adds to its tix file, and an hpc that prints its
# arguments.
coverage_world() {
  stub cabal 'echo "cabal $*" >>"$log"
    case "$1" in
      build)
        for mix in l/run/vanilla/mix/run/State.Run l/testlib/vanilla/mix/testlib/Doubles l/store-tests/vanilla/mix/store-tests/StoreSpecs t/unit-test/vanilla/mix/unit-test/Main; do
          mkdir -p "dist-coverage/build/${mix%/*}"
          touch "dist-coverage/build/$mix.mix"
        done ;;
      list-bin) command -v suite ;;
    esac'
  stub suite 'echo "suite $*" >>"$log"; echo ran >>"$HPCTIXFILE"'
  stub hpc 'echo "hpc $*"'
}

# The golden $1 holding `golden`, last written at $2, and its `.actual`
# holding `actual`, last written at $3.
golden_pair() {
  mkdir -p "${1%/*}"
  echo golden >"$1"
  echo actual >"$1.actual"
  touch -d "$2" "$1"
  touch -d "$3" "$1.actual"
}

# The package database $1 with an entry for each unit after it.
registered_units() {
  mkdir -p "$1"
  local unit
  for unit in "${@:2}"; do
    touch "$1/$unit.conf"
  done
}

# A worktree of package_repo's checkout at $BATS_TEST_TMPDIR/$1.
worktree() {
  git worktree add -q --detach "$BATS_TEST_TMPDIR/$1"
}

# A built dist-newstyle in the package dir $1, marked $2, last written at $3.
warm_dist() {
  mkdir -p "$1/dist-newstyle/build"
  echo "$2" >"$1/dist-newstyle/build/which"
  touch "$1/dist-newstyle/build/Main.o"
  touch -d "$3" "$1/dist-newstyle"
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
