#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs, and a masked failure fails the assertion around it
# chief close-issue and what every command shares, assembled as default.nix
# splices it. `state` is a double that prints its arguments. archive.bats
# covers chief archive.

load ../../shell-check/test_helper

setup() {
  export WORK="$BATS_TEST_TMPDIR"
  export HOME="$WORK/home" XDG_STATE_HOME="$WORK/state-home"
  mkdir -p "$HOME"
  stub state 'echo "kernel: $*"
[ ! -e /dev/fd/9 ] || echo "state holds the lock"'
}

# The assembled script, its settings as default.nix's toShellVars writes them.
chief() {
  {
    echo "lock_seconds=${lock_seconds:-5}"
    echo "source '$BATS_TEST_DIRNAME/archive.sh'"
    echo "source '$BATS_TEST_DIRNAME/chief.sh'"
    echo 'main "$@"'
  } >"$WORK/chief"
  timeout 30 bash -euo pipefail "$WORK/chief" "$@"
}

@test "close-issue passes its flags to the kernel as they are, without the lock's descriptor" {
  run --separate-stderr chief close-issue a/b#1 --reason completed --why "two  words"

  [ "$status $output" = "0 kernel: chief close-issue a/b#1 --reason completed --why two  words" ] ||
    fail "$status $output $stderr"
}

@test "the kernel's refusal ends close-issue with its exit and words" {
  stub state 'echo "not chief" >&2; exit 2'

  run --separate-stderr chief close-issue a/b#1 --reason completed --why "done"

  [ "$status$output $stderr" = "2 not chief" ] || fail "$status $output $stderr"
}

@test "close-issue holds the lock while the kernel works" {
  stub state 'if flock -n "$XDG_STATE_HOME/chief/start.lock" true; then echo free; else echo held; fi'

  run --separate-stderr chief close-issue a/b#1

  [ "$status $output" = "0 held" ] || fail "$status $output $stderr"
}

@test "close-issue waits for the lock, and is refused while a start keeps it" {
  mkdir -p "$XDG_STATE_HOME/chief"
  exec 8>"$XDG_STATE_HOME/chief/start.lock"
  flock 8

  lock_seconds=0 run --separate-stderr chief close-issue a/b#1 8>&-

  [ "$status$output" = 2 ] || fail "$status $output $stderr"
  [[ "$stderr" == *"another chief start still runs"*"fix: "* ]] || fail "$stderr"
}

@test "close-issue --help prints the kernel's, without the lock" {
  run --separate-stderr chief close-issue --help

  [ "$status $output" = "0 kernel: chief close-issue --help" ] || fail "$status $output $stderr"
  [ ! -e "$XDG_STATE_HOME/chief" ] || fail "the lock was taken"
}

@test "an unknown command prints the usage on stderr, exit 2" {
  run --separate-stderr chief stop

  [ "$status$output" = 2 ] || fail "$status $output"
  [[ "$stderr" == "usage: chief archive "* ]] || fail "$stderr"
}
