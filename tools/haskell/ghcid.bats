#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs, and a masked failure fails the assertion around it
# The session client's verdicts, against hand-written session files, and the
# daemon's launch and reaping with stubs: the daemon itself needs GHC, so
# `nix run .#kernel-quick-typecheck` covers it.

load ../shell-check/test_helper.bash

setup() {
  # shellcheck source=tools/haskell/report.sh
  source "$BATS_TEST_DIRNAME/report.sh"
  # shellcheck source=tools/haskell/ghcid.sh
  source "$BATS_TEST_DIRNAME/ghcid.sh"
  name=kernel
  source_dirs=(src)
  skipped_dirs=(e2e)
  failure_report=dist-newstyle/hspec-failures
  cabal_files=(state.cabal)
  cd "$BATS_TEST_TMPDIR" || exit
  mkdir -p src state
  echo 'exposed-modules: A' >state.cabal
  touch src/A.hs
  session_paths "$BATS_TEST_TMPDIR/state"
  touch -d '-1 minute' state.cabal src/A.hs
  touch -d '-30 seconds' "$session"
  stub systemd-escape 'echo "escaped$2" | tr / -'
  stub journalctl 'exit 1'
}

teardown() { stop_background; }

@test "a green verdict is one line without its time" {
  echo 'All good (3 modules, at 12:00:01)' >"$outf"
  run report
  [ "$status" -eq 0 ]
  [ "$output" = 'All good (3 modules)' ]
}

@test "a red verdict is GHC's output, capped" {
  max_report_lines=2
  printf 'src/A.hs:1:1: error\nline\nline\nline\n' >"$outf"
  run report
  [ "$status" -eq 1 ]
  [ "${lines[2]}" = "[... 2 more lines, see $outf]" ]
}

@test "a verdict older than a source edit is stale" {
  echo 'All good' >"$outf"
  [ -z "$(stale_inputs)" ]
  touch src/A.hs
  [ "$(stale_inputs)" = src/A.hs ]
}

@test "a cabal edit after the session started is stale" {
  echo 'All good' >"$outf"
  touch state.cabal
  [ "$(stale_inputs)" = state.cabal ]
}

# ghcid's forced reload, for the fake daemons: each change to the trigger $2
# runs one load, the command after it, and re-touches the verdict $1 until it
# is newer than the trigger as it was when that load started, whatever the
# clock's granularity. Never newer than a later request: ghcid writes a load's
# verdict once, so it cannot end after a request it did not see.
reload_on_trigger() {
  local outf=$1 trigger=$2 request=$BATS_TEST_TMPDIR/request seen=""
  shift 2
  while :; do
    until [ "$(stat -c %y "$trigger" 2>/dev/null)" != "$seen" ]; do sleep 0.05; done
    touch -r "$trigger" "$request"
    seen=$(stat -c %y "$request")
    "$@"
    until [ "$outf" -nt "$request" ]; do
      sleep 0.01
      touch "$outf"
    done
  done
}
export -f reload_on_trigger

# A live daemon whose verdict settled, a stand-in for one GHCi stopped at a
# failing module: a later source edit is outside what it loaded.
settled_daemon() {
  in_background bash -c 'reload_on_trigger "$@"' "ghcid --outputfile $outf" "$outf" "$test_trigger"
  # Until the fork execs bash, its command line is this test's.
  wait_until pgrep -f "$daemon_match"
  version=1
  echo "$version" >"$stamp"
  respawn_on=()
  settle_seconds=0
  spawn_seconds=0
}

# src/B.hs, listed in the cabal file before the session began, written now.
new_listed_module() {
  echo 'exposed-modules: A, B' >state.cabal
  touch -d '-1 minute' state.cabal
  touch src/B.hs
}

@test "a red verdict that stopped watching still shows GHC's errors" {
  printf 'src/A.hs:1:1: error\n' >"$outf"
  touch -d '-10 seconds' "$outf"
  new_listed_module
  settled_daemon
  run typecheck
  [ "$status" -eq 1 ]
  [ "${lines[0]}" = 'src/A.hs:1:1: error' ]
  [ "${lines[-1]}" = src/B.hs ]
}

@test "a listed module ghcid is not watching is no green verdict" {
  echo 'All good' >"$outf"
  touch -d '-10 seconds' "$outf"
  new_listed_module
  settled_daemon
  run typecheck
  [ "$status" -eq 2 ]
  [ "${lines[*]}" = 'kernel: ghcid is not watching these, so they cannot be checked: src/B.hs' ]
}

@test "an unlisted module is refused even when the verdict is newer" {
  mkdir src/B
  touch -d '-20 seconds' src/B/CSpec.hs
  echo 'All good' >"$outf"
  settled_daemon
  run typecheck
  [ "$status" -eq 2 ]
  [[ "${lines[0]}" == 'state.cabal does not list these'* ]]
  [ "${lines[-1]}" = src/B/CSpec.hs ]
}

# A stand-in for ghcid with loads that overlap an edit of src/A.hs. Each load
# writes the snapshot of src/A.hs taken as it started. The first, started
# before the edit, writes once the test marks the edit done, so its verdict
# holds. The next, also started before the edit, is running at the first
# request and ends after it. Every load after that snapshots the edit.
slow_daemon() {
  in_background bash -c '
snap=$(<src/A.hs)
touch "$BATS_TEST_TMPDIR/loading"
wait_for "$BATS_TEST_TMPDIR/edited"
printf "%s\n" "$snap" >"$1"
load() {
  printf "%s\n" "$snap" >"$1"
  snap=$(<src/A.hs)
}
reload_on_trigger "$1" "$2" load "$1"' "ghcid --outputfile $outf" "$outf" "$test_trigger"
  wait_for "$BATS_TEST_TMPDIR/loading"
  version=1
  echo "$version" >"$stamp"
  respawn_on=()
  wait_seconds=10
}

@test "a verdict from a load already running at the request is not reported" {
  echo 'All good' >src/A.hs
  slow_daemon
  echo 'src/A.hs:1:1: error' >src/A.hs
  touch "$BATS_TEST_TMPDIR/edited"
  run typecheck
  [ "$status" -eq 1 ]
  [ "$output" = 'src/A.hs:1:1: error' ]
}

@test "a filter that runs no example fails" {
  request_id=7
  echo '7 0 0' >"$test_result"
  run report_run Nothing
  [ "$status" -eq 1 ]
  [ "$output" = 'kernel: no test matches "Nothing"' ]
}

@test "a filter of several patterns that runs no example names them all" {
  request_id=7
  echo '7 0 0' >"$test_result"
  run report_run /State.Foo/ bar
  [ "$status" -eq 1 ]
  [ "$output" = 'kernel: no test matches "/State.Foo/" "bar"' ]
}

# Spec files in two test dirs, as the kernel's test/ and e2e/ hold them.
spec_tree() {
  source_dirs=(src test e2e)
  mkdir -p test/State/Run test/Data e2e/State
  touch test/State/FooSpec.hs test/State/FooBarSpec.hs test/State/Run/EventSpec.hs \
    test/Data/FooSpec.hs e2e/State/CliSpec.hs e2e/State/GitSpec.hs
}

@test "a FooSpec token selects exactly its module's describe path" {
  spec_tree
  parse_quick_test EventSpec
  [ "${matches[*]}" = /State.Run.Event/ ]
}

@test "a module name selects its spec file" {
  spec_tree
  parse_quick_test State.Run.EventSpec
  [ "${matches[*]}" = /State.Run.Event/ ]
}

@test "a spec path, from the repository root or the package, selects its module" {
  spec_tree
  parse_quick_test kernel/test/State/FooSpec.hs State/Run/EventSpec.hs
  [ "${#matches[@]}" -eq 2 ]
  [ "${matches[0]}" = /State.Foo/ ]
  [ "${matches[1]}" = /State.Run.Event/ ]
}

@test "a spec nested below its source dir is named from its first capitalized folder" {
  source_dirs=(features)
  mkdir -p features/facts/gaps/tests/Facts/Gaps/View
  touch features/facts/gaps/tests/Facts/Gaps/View/ReportSpec.hs
  parse_quick_test ReportSpec
  [ "${matches[*]}" = /Facts.Gaps.View.Report/ ]
}

@test "a FooSpec in two dirs selects both modules and names them" {
  spec_tree
  run parse_quick_test FooSpec
  [ "$status" -eq 0 ]
  [[ "$output" == *"FooSpec runs Data.Foo State.Foo"* || "$output" == *"FooSpec runs State.Foo Data.Foo"* ]]
  parse_quick_test FooSpec 2>/dev/null
  [ "${#matches[@]}" -eq 2 ]
}

@test "each -m starts its own pattern, and the bare words after it join it" {
  parse_quick_test -m a b --match c d
  [ "${#matches[@]}" -eq 2 ]
  [ "${matches[0]}" = 'a b' ]
  [ "${matches[1]}" = 'c d' ]
}

@test "bare words with no -m join into one pattern" {
  parse_quick_test State Table
  [ "${matches[*]}" = 'State Table' ]
  [ "${#matches[@]}" -eq 1 ]
}

@test "a token naming no spec file fails before any run" {
  spec_tree
  run parse_quick_test MissingSpec
  [ "$status" -eq 2 ]
  [[ "$output" == *'no spec file matches "MissingSpec"'* ]]
}

@test "an unknown option is a usage error" {
  run parse_quick_test --bogus
  [ "$status" -eq 2 ]
  [[ "$output" == *'usage: kernel-quick-test'* ]]
}

@test "arguments that select nothing are a usage error, not the whole suite" {
  run parse_quick_test -m
  [ "$status" -eq 2 ]
  [[ "$output" == *'usage: kernel-quick-test'* ]]
}

@test "a request passes each pattern as its own --match, with an absolute failure report" {
  test_flags=(--seed=351)
  matches=(/State.Foo/ 'a b')
  rerun=true
  request_run
  mapfile -t args < <(tail -n +2 "$test_request")
  has_pair() {
    local i
    for i in "${!args[@]}"; do
      [ "${args[i]}" != "$1" ] || [ "${args[i + 1]-}" != "$2" ] || return 0
    done
    return 1
  }
  has_pair --match /State.Foo/
  has_pair --match 'a b'
  [[ " ${args[*]} " == *" --failure-report=$PWD/dist-newstyle/hspec-failures "* ]]
  [[ " ${args[*]} " == *' --rerun '* ]]
}

# A quick-test call in a checkout: a run that reached the daemon fails fast
# on the stubbed nix rather than waiting for a verdict.
quick_test_checkout() {
  git init -q
  export XDG_CACHE_HOME=$BATS_TEST_TMPDIR/cache
  stub nix 'exit 0'
  stub systemctl 'echo'
  stub kernel-ghcid-watchdog 'exit 0'
  spawn_seconds=0
  mkdir -p e2e/State
  touch e2e/State/CliSpec.hs e2e/State/GitSpec.hs e2e/State/Helpers.hs
}

@test "every quick-test run counts the spec modules of the suites it skips" {
  quick_test_checkout
  run run_quick_test --rerun
  [[ "$output" == *'kernel: skipped 2 spec modules in e2e (run kernel-e2e)'* ]]
}

@test "--rerun with no failure report runs nothing" {
  quick_test_checkout
  run run_quick_test --rerun
  [ "$status" -eq 0 ]
  [[ "$output" == *'kernel: no failure recorded'* ]]
}

@test "--rerun after a green run runs nothing" {
  quick_test_checkout
  mkdir dist-newstyle
  echo 'FailureReport {failureReportSeed = 351, failureReportMaxSuccess = 100, failureReportMaxSize = 100, failureReportMaxDiscardRatio = 10, failureReportPaths = []}' >dist-newstyle/hspec-failures
  run run_quick_test --rerun
  [ "$status" -eq 0 ]
  [[ "$output" == *'kernel: no failure recorded'* ]]
}

@test "a lock whose owner died is taken over" {
  mkdir "$lock"
  echo 999999999 >"$lock/owner"
  acquire_lock
  [ "$(<"$lock/owner")" = "$$" ]
}

# A daemon launch with nix and the watchdog stubbed to record their arguments.
# Each record lands whole, by a rename, since the test reads it once it exists.
launch_daemon() {
  root=$BATS_TEST_TMPDIR
  stub nix 'printf "%s\n" "$*" >"$BATS_TEST_TMPDIR/nix.args.tmp"
mv "$BATS_TEST_TMPDIR/nix.args.tmp" "$BATS_TEST_TMPDIR/nix.args"'
  stub kernel-ghcid-watchdog 'printf "%s\n" "$@" >"$BATS_TEST_TMPDIR/watchdog.args.tmp"
mv "$BATS_TEST_TMPDIR/watchdog.args.tmp" "$BATS_TEST_TMPDIR/watchdog.args"'
  # Refuses a second unit of one name, as systemd does.
  stub systemd-run 'printf "%s\n" "$*" >"$BATS_TEST_TMPDIR/systemd-run.args"
while [ "$1" != nix ]; do
  [ ! -e "$BATS_TEST_TMPDIR/${1#--unit=}.scope" ] || exit 1
  shift
done
exec "$@"'
  start_daemon
  wait_for "$BATS_TEST_TMPDIR/nix.args"
  wait_for "$BATS_TEST_TMPDIR/watchdog.args"
}

@test "on the factory the daemon runs in a capped scope under ghci.slice" {
  stub systemctl '[ "$*" = "--user show -p FragmentPath --value ghci.slice" ] && echo /etc/systemd/user/ghci.slice'
  launch_daemon
  [[ "$(<"$BATS_TEST_TMPDIR/systemd-run.args")" == "--user --scope --collect --quiet --unit=ghcid-escaped${PWD//\//-} --slice=ghci.slice -p MemoryMax=16G -p MemorySwapMax=0 nix develop $root#kernel "* ]]
}

@test "without a ghci.slice unit file the daemon starts as a plain process" {
  stub systemctl 'echo'
  launch_daemon
  [ ! -e "$BATS_TEST_TMPDIR/systemd-run.args" ]
  [[ "$(<"$BATS_TEST_TMPDIR/nix.args")" == "develop $root#kernel "* ]]
}

@test "the watchdog of a package below the root watches the worktree root" {
  stub systemctl 'echo'
  cd src
  launch_daemon
  [ "$(sed -n 2p "$BATS_TEST_TMPDIR/watchdog.args")" = "$root" ]
}

# One watchdog tick over a live daemon, `daemon`, with the worktree root $1. Then
# the watchdog's loop ends, so one that spares the daemon returns too.
watch_once() {
  in_background bash -c 'sleep 1000; :' "ghcid --outputfile $outf"
  daemon=$!
  # Until the fork execs bash, its command line is this test's.
  wait_until pgrep -f "$daemon_match"
  # Any sleep but the tick is a real one.
  REAL_SLEEP=$(command -v sleep)
  export REAL_SLEEP
  stub sleep '[ "$1" = 60 ] || exec "$REAL_SLEEP" "$@"
[ ! -e "$BATS_TEST_TMPDIR/slept" ] || exit 1
touch "$BATS_TEST_TMPDIR/slept"'
  run_ghcid_watchdog "$state" "$1"
}

@test "the watchdog stops the daemon once its worktree is removed" {
  touch "$lastuse"
  watch_once "$BATS_TEST_TMPDIR/removed"
  wait_until dead "$daemon"
}

@test "the watchdog spares a session used 29 minutes ago" {
  touch -d '-29 minutes' "$lastuse"
  watch_once "$BATS_TEST_TMPDIR"
  alive "$daemon"
}

@test "the watchdog stops a session used 31 minutes ago" {
  touch -d '-31 minutes' "$lastuse"
  watch_once "$BATS_TEST_TMPDIR"
  wait_until dead "$daemon"
}

@test "the daemon starts although a dead one left its scope" {
  # `stop` waits for the scope's processes, so it is no use before the kill, and
  # the unit stays loaded for a moment after it.
  stub systemctl 'unit=$BATS_TEST_TMPDIR/${*: -1}
case "$*" in
  "--user show -p FragmentPath "*) echo /etc/systemd/user/ghci.slice ;;
  "--user kill --signal=KILL "*) touch "$unit.killed" ;;
  "--user stop "*) mv "$unit.killed" "$unit.stopped" ;;
  "--user show -p LoadState --value "*)
    if [ -e "$unit" ]; then echo loaded; else echo not-found; fi
    [ ! -e "$unit.stopped" ] || rm -f "$unit"
    ;;
esac'
  touch "$BATS_TEST_TMPDIR/ghcid-escaped${PWD//\//-}.scope"
  launch_daemon
  [ -e "$BATS_TEST_TMPDIR/nix.args" ]
}

@test "a cabal edit after the start respawns the session" {
  settled_daemon
  run needs_start
  [ "$status" -eq 1 ]
  touch -d '+1 second' state.cabal
  needs_start
}

@test "ghcid itself never restarts" {
  stub systemctl 'echo'
  launch_daemon
  [[ "$(<"$BATS_TEST_TMPDIR/nix.args")" != *--restart* ]]
}

@test "the daemon and its watchdog hold no lock of the caller" {
  stub systemctl 'echo'
  root=$BATS_TEST_TMPDIR
  local record='fds=$BATS_TEST_TMPDIR/${0##*/}.fds
readlink "/proc/$$/fd/"* >"$fds.tmp"
mv "$fds.tmp" "$fds"'
  stub nix "$record"
  stub kernel-ghcid-watchdog "$record"
  exec 9>"$BATS_TEST_TMPDIR/caller.lock"
  start_daemon
  wait_for "$BATS_TEST_TMPDIR/nix.fds"
  wait_for "$BATS_TEST_TMPDIR/kernel-ghcid-watchdog.fds"
  ! grep caller.lock "$BATS_TEST_TMPDIR"/*.fds || fail "the lock leaked"
}

@test "a verdict on no module is no verdict" {
  echo 'Home units are not closed.' >"$logf"
  echo 'All good (0 modules, at 12:00:01)' >"$outf"
  settled_daemon
  run typecheck
  [ "$status" -eq 2 ]
  [[ "$output" == *'loaded no module'*'Home units are not closed.'* ]]
}

@test "a verdict on no module that stopped watching is no verdict" {
  echo 'All good (0 modules, at 12:00:01)' >"$outf"
  touch -d '-10 seconds' "$outf"
  new_listed_module
  settled_daemon
  run typecheck
  [ "$status" -eq 2 ]
  [[ "$output" == *'loaded no module'* ]]
}

@test "a stopped ghcid still in the process table is no verdict" {
  echo 'Ghcid has stopped.' >"$outf"
  touch -d '-10 seconds' "$outf"
  settled_daemon
  run typecheck
  [ "$status" -eq 2 ]
  [[ "${lines[0]}" == *'the ghcid daemon exited'* ]]
}

# A test run asked for, with the daemon in the process table only until
# spawned_by.
requested_run() {
  touch "$stamp"
  echo 'the last line' >"$logf"
  request_id=7
  spawned_by=0
}

@test "a load of no module mid-run is no verdict" {
  requested_run
  spawned_by=$((EPOCHSECONDS + 20))
  touch -d '-10 seconds' "$test_trigger"
  echo 'All good (0 modules, at 12:00:01)' >"$outf"
  run await_run
  [ "$status" -eq 2 ]
  [[ "$output" == *'loaded no module'* ]]
}

@test "a ghcid that stops mid-run is no verdict while its process still ends" {
  requested_run
  spawned_by=$((EPOCHSECONDS + 20))
  touch -d '-10 seconds' "$test_trigger"
  echo 'Ghcid has stopped.' >"$outf"
  run await_run
  [ "$status" -eq 2 ]
  [[ "${lines[0]}" == *'the ghcid daemon exited'* ]]
}

@test "a daemon killed for memory mid-run says so on line 1 and shows the log" {
  requested_run
  touch -d @1000000000 "$stamp"
  # Only this scope's kill, since this session's start, as the journal filters.
  stub journalctl 'args=" $* "
[[ "$args" == *" MESSAGE_ID=fe6faa94e7774663a0da52717891d8ef "* ]] || exit 0
[[ "$args" == *" --unit ghcid-escaped${PWD//\//-}.scope "* ]] || exit 0
[[ "$args" == *" --since @1000000000.000000 "* ]] || exit 0
echo "A process of this unit has been killed by the OOM killer."'
  run await_run
  [ "$status" -eq 2 ]
  [[ "${lines[0]}" == *'out of memory'* ]]
  [ "${lines[-1]}" = 'the last line' ]
}

@test "a daemon that exits mid-run for another reason claims no memory kill" {
  requested_run
  stub journalctl 'case "$*" in
  *MESSAGE_ID=*) ;;
  *) echo "Started the scope." ;;
esac'
  run await_run
  [ "$status" -eq 2 ]
  [[ "${lines[0]}" == *'exited mid-run'* ]]
  [[ "$output" != *'out of memory'* ]]
}
