#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs, and a masked failure fails the assertion around it
# chief close-issue, watch, merge and what every command shares, assembled as
# default.nix splices it. `state` is a double that prints its arguments.
# archive.bats covers chief archive.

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
    echo "sessions_program=/store/claude-sessions"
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

# The kernel, printing the session program it was given and its arguments, one a line.
stub_told() {
  stub state 'printf "<%s>\n" "$CHIEF_SESSIONS" "$@"'
}

@test "watch asks the kernel, with the digest when there is one" {
  stub_told
  run --separate-stderr chief watch
  [ "$output" = $'</store/claude-sessions>\n<chief>\n<watch>' ] || fail "$output $stderr"

  run --separate-stderr chief watch 0123456789abcdef
  [ "$output" = $'</store/claude-sessions>\n<chief>\n<watch>\n<0123456789abcdef>' ] || fail "$output $stderr"
}

@test "merge hands the kernel each argument as it was given" {
  stub_told
  run --separate-stderr chief merge https://github.com/o/r/pull/1 --judged abc "two  words, \"quoted\""

  [ "$output" = '</store/claude-sessions>
<chief>
<merge>
<https://github.com/o/r/pull/1>
<--judged>
<abc>
<two  words, "quoted">' ] || fail "$output $stderr"
}

@test "a session program the caller names is not the one asked" {
  stub_told
  CHIEF_SESSIONS=/tmp/always-idle run --separate-stderr chief merge url

  [[ "$output" == "</store/claude-sessions>"* ]] || fail "$output $stderr"
}

@test "the kernel's stdout, stderr and exit code are chief's" {
  stub state 'echo said; echo why >&2; exit 7'
  local verb
  for verb in watch merge; do
    run --separate-stderr chief "$verb"
    [ "$status $output $stderr" = "7 said why" ] || fail "$verb: $status $output $stderr"
  done
}

@test "no command or an unknown one prints the usage on stderr, exit 2" {
  run --separate-stderr chief
  [ "$status" -eq 2 ] || fail "exit $status"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == "usage: chief "* ]] || fail "$stderr"

  run --separate-stderr chief stop
  [ "$status" -eq 2 ] || fail "exit $status"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == "usage: chief "* ]] || fail "$stderr"
}
