#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2030,SC2031,SC2154,SC2312 # a stub's body expands when the stub runs, each test sets its own EXITS, bats sets stderr, and a count that fails is no number
# serve-loop.sh around a stand-in for the server, with no wait between starts
# but where a test needs one.

load ../../../tools/shell-check/test_helper

# The server's first start ends with the first word of EXITS, and so on. Past
# the last it ends with 0.
setup() {
  export WORK="$BATS_TEST_TMPDIR"
  stub server '
    echo start >>"$WORK/starts"
    set -- $EXITS 0
    shift $(($(wc -l <"$WORK/starts") - 1))
    exit "$1"'
}

serve() {
  bash -euo pipefail "$BATS_TEST_DIRNAME/serve-loop.sh" "$@"
}

starts() {
  wc -l <"$WORK/starts" | tr -d ' '
}

# in_group <seconds> <program>: the loop in a process group of its own, as a
# terminal gives it one. Its pid, the group's too, is in $group.
in_group() {
  set -m
  bash -euo pipefail "$BATS_TEST_DIRNAME/serve-loop.sh" "$@" 2>"$WORK/stderr" 3>&- &
  group=$!
  set +m
}

# Waits, for 10 s at most, until <file> holds <text>.
until_holds() {
  for _ in $(seq 100); do
    ! grep -qs "$2" "$1" || return 0
    sleep 0.1
  done
  fail "$1 never held: $2"
}

# end_group <signal>: signals the group and sets $code to the loop's exit code.
end_group() {
  kill "-$1" -- "-$group"
  code=0
  wait "$group" || code=$?
}

@test "starts again after Claude Code's own stops, a crash and a kill" {
  export EXITS="4 69 2 139 137"

  run --separate-stderr serve 0 server

  [ "$status" -eq 0 ]
  [ "$(starts)" = 6 ]
  [[ $stderr == *"stopped with exit code 69. It starts again in 0 seconds."* ]]
}

@test "a first start that fails with 1 ends it, for a person to read why" {
  export EXITS=1

  run serve 1000 server

  [ "$status" -eq 1 ]
  [ "$(starts)" = 1 ]
}

@test "a first start that served as long as the wait starts again after a 1" {
  stub sleep 'exit 0'
  # A function runs in the loop's own shell, so it can move the loop's clock.
  long_server() {
    SECONDS=$((SECONDS + 1000))
    server
  }
  export -f long_server
  export EXITS=1

  run serve 1000 long_server

  [ "$status" -eq 0 ]
  [ "$(starts)" = 2 ]
}

@test "a later 1 starts again" {
  stub sleep 'exit 0'
  export EXITS="4 1 1"

  run serve 1000 server

  [ "$status" -eq 0 ]
  [ "$(starts)" = 4 ]
}

@test "a server that was asked to stop ends it with 0" {
  for asked in 0 129 130 143; do
    rm -f "$WORK/starts"
    export EXITS="$asked 4"

    run serve 0 server

    [ "$status" -eq 0 ]
    [ "$(starts)" = 1 ] || fail "$asked started again"
  done
}

@test "a signal while it serves lets the server clean up, then ends it with 0" {
  stub slow-server '
    trap "echo cleaned >>\"$WORK/log\"; exit 4" HUP INT TERM
    echo serving >>"$WORK/log"
    while true; do sleep 0.1; done'
  for signal in HUP INT TERM; do
    rm -f "$WORK/log"
    in_group 0 slow-server
    until_holds "$WORK/log" serving

    end_group "$signal"

    [ "$code" -eq 0 ] || fail "$signal: exit code $code"
    [ "$(<"$WORK/log")" = $'serving\ncleaned' ] || fail "$signal: $(<"$WORK/log")"
  done
}

@test "a signal while it waits ends it at once with 0" {
  for signal in HUP INT TERM; do
    rm -f "$WORK/starts" "$WORK/stderr"
    export EXITS=4
    in_group 1000 server
    until_holds "$WORK/stderr" "starts again in 1000 seconds"

    end_group "$signal"

    [ "$code" -eq 0 ] || fail "$signal: exit code $code"
    [ "$(starts)" = 1 ] || fail "$signal: started again"
  done
}
