#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs, and a masked failure fails the assertion around it
# state-listener-start, assembled as default.nix splices it, with `state` a
# stub listener: it records its args and env, holds the port as a directory
# (a second one fails as a bind does), writes to both its streams and stays
# up until the test ends. The listener itself is tested in the kernel's suites.

load ../../../tools/shell-check/test_helper

setup() {
  export WORK="$BATS_TEST_TMPDIR" PORT="$BATS_TEST_TMPDIR/port"
  export HOME="$WORK/home" XDG_STATE_HOME="$WORK/state"
  mkdir -p "$HOME"
  # Its paths written in: it runs in the scrubbed env.
  stub state "port='$PORT'"'
if ! mkdir "$port" 2>/dev/null; then
  echo "state listener: port 4318 is in use" >&2
  exit 1
fi
echo "$$" >"$port/pid"
echo "state $*" >"$port/args"
env >"$port/env"
echo "to stdout"
echo "to stderr" >&2
exec sleep 60'
  # No user systemd, as on macOS; a test that wants one stubs it.
  stub systemctl 'exit 1'
  # Records its own flags, then runs the command after `--`.
  stub systemd-run 'flags=(); while [ "$1" != -- ]; do flags+=("$1"); shift; done; shift
echo "systemd-run ${flags[*]}" >"$WORK/systemd-run"; exec "$@"'
}

teardown() {
  [ ! -e "$PORT/pid" ] || kill "$(cat "$PORT/pid")" 2>/dev/null || true
}

# The assembled script, its settings as default.nix's toShellVars writes
# them, fed a SessionStart payload it never reads. Its own `timeout` fails the
# run should the script, or a pipe the listener kept open, hold it. Without
# bats's fd 3, which the listener would hold past the test.
start() {
  {
    echo "state=state"
    echo "port=4318"
    echo "source '$BATS_TEST_DIRNAME/start.sh'"
    echo 'main'
  } >"$WORK/start"
  run --separate-stderr timeout 5 bash -euo pipefail "$WORK/start" 3>&- <<<'{"hook_event_name":"SessionStart"}'
}

@test "exits 0 at once and silent, the listener still up after it" {
  start

  [ "$status" -eq 0 ]
  [ -z "$output" ]
  [ -z "$stderr" ]
  wait_for "$PORT/env"
  [ "$(cat "$PORT/args")" = "state listener --port 4318" ]
  alive "$(cat "$PORT/pid")"
}

@test "passes the listener no env but HOME, PATH and XDG_STATE_HOME" {
  export ANTHROPIC_API_KEY=key GH_TOKEN=token CLAUDE_CODE_OAUTH_TOKEN=oauth

  start

  [ "$status" -eq 0 ]
  wait_for "$PORT/env"
  ! grep -q -e '^ANTHROPIC_API_KEY=' -e '^GH_TOKEN=' -e '^CLAUDE_CODE_OAUTH_TOKEN=' "$PORT/env" ||
    fail_showing "$PORT/env" "a token reached the listener"
  grep -qx "HOME=$HOME" "$PORT/env"
  grep -qx "XDG_STATE_HOME=$XDG_STATE_HOME" "$PORT/env"
  grep -q '^PATH=' "$PORT/env"
}

@test "appends the listener's stderr to listener.log in the state dir, its stdout nowhere" {
  start

  wait_for "$PORT/env"
  wait_for "$XDG_STATE_HOME/state/listener.log"
  [ "$(cat "$XDG_STATE_HOME/state/listener.log")" = "to stderr" ] ||
    fail_showing "$XDG_STATE_HOME/state/listener.log" "the log holds more than stderr"
}

@test "creates the state dir and its missing parents for the user only" {
  umask 022

  start

  [ "$status" -eq 0 ]
  [ "$(stat -c %a "$XDG_STATE_HOME")" = 700 ]
  [ "$(stat -c %a "$XDG_STATE_HOME/state")" = 700 ]
}

@test "leaves the mode of a state dir already there" {
  mkdir -p "$XDG_STATE_HOME/state"
  chmod 755 "$XDG_STATE_HOME/state"

  start

  [ "$status" -eq 0 ]
  [ "$(stat -c %a "$XDG_STATE_HOME/state")" = 755 ]
}

@test "logs under HOME when XDG_STATE_HOME is unset, and passes none" {
  unset XDG_STATE_HOME

  start

  wait_for "$PORT/env"
  wait_for "$HOME/.local/state/state/listener.log"
  ! grep -q '^XDG_STATE_HOME=' "$PORT/env" || fail_showing "$PORT/env" "XDG_STATE_HOME passed"
}

@test "exits 0 on a second start, whose listener fails to bind, the first still up" {
  start
  wait_for "$PORT/env"

  start

  [ "$status" -eq 0 ]
  [ -z "$output" ]
  [ -z "$stderr" ]
  local tries
  for ((tries = 0; tries < 1000; tries++)); do
    ! grep -q 'port 4318 is in use' "$XDG_STATE_HOME/state/listener.log" || break
    sleep 0.01
  done
  grep -q 'port 4318 is in use' "$XDG_STATE_HOME/state/listener.log"
  alive "$(cat "$PORT/pid")"
}

@test "starts it in its own user scope under a user systemd" {
  stub systemctl 'exit 0'

  start

  [ "$status" -eq 0 ]
  wait_for "$PORT/env"
  [ "$(cat "$WORK/systemd-run")" = "systemd-run --user --scope --collect --quiet" ] ||
    fail_showing "$WORK/systemd-run" "not in a scope of its own"
}

@test "starts it with no systemd-run without a user systemd" {
  start

  wait_for "$PORT/env"
  [ ! -e "$WORK/systemd-run" ]
}
