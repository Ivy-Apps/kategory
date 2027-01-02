#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2030,SC2031,SC2034,SC2154 # wrapper-test-helper reads what a test sets, a stub's body expands when the stub runs, each test sets its own world, and bats sets stderr
# remote-control.sh inside the whole claude-kategory-rc wrapper, with the real
# git, jq and restart loop. claude, the relay and what keeps the machine awake
# are stand-ins.

load ../../../tools/shell-check/test_helper
load wrapper-test-helper

# A HERDR tab, a git repository and a claude.ai login: each refusal's test
# takes one of them away.
setup() {
  wrapper_world
  before_load=(../relay/trust.sh may-serve.sh remote-control.sh)
  keep_awake=(keep-awake)
  serve_loop=(bash -euo pipefail "$BATS_TEST_DIRNAME/serve-loop.sh" 0)
  export GIT_CEILING_DIRECTORIES="$WORK"
  unset CLAUDE_RELAY_REMOTE_CONTROL CLAUDE_CODE_RETRY_WATCHDOG

  stub claude-kategory-relay '[ "$*" = inside ] && exit "$INSIDE"'
  # Holds the machine awake while the program it gets runs, if it can.
  stub keep-awake '
    [ "$AWAKE" = yes ] || exit 1
    export HELD_AWAKE=yes
    exec "$@"'
  # `auth status` answers as Claude Code does. Anything else is the start.
  stub claude '
    if [ "$*" = "auth status" ]; then
      printf "{\"authMethod\": \"%s\"}\n" "$AUTH_METHOD"
      exit "$AUTH_EXIT"
    fi
    printf "%s\n" "$*" >>"$WORK/started"
    printf "%s\n" "args: $*" "mode: $CLAUDE_RELAY_PERMISSION_MODE" "marker: $CLAUDE_RELAY_REMOTE_CONTROL" \
      "awake: ${HELD_AWAKE-no}" "watchdog: ${CLAUDE_CODE_RETRY_WATCHDOG-}"
    # The first start ends with the first word of SERVER_EXITS, and so on.
    set -- $SERVER_EXITS
    shift $(($(wc -l <"$WORK/started") - 1))
    exit "$1"'
  export INSIDE=0 AUTH_METHOD=claude.ai AUTH_EXIT=0 SERVER_EXITS=0 AWAKE=yes

  mkdir "$WORK/repository" "$WORK/elsewhere"
  git init --quiet "$WORK/repository"
  cd "$WORK/repository" || return
}

# The last launch stopped with $1 on stderr, and no server started.
assert_refused() {
  [ "$status" -eq 1 ] || fail "exit code $status"
  [[ $stderr == *"$1"* ]] || fail "stderr: $stderr"
  [ ! -e "$WORK/started" ] || fail "a server started"
}

@test "outside HERDR it says to start HERDR first" {
  export INSIDE=1

  run --separate-stderr launch

  assert_refused "start HERDR first"
}

@test "an unclear answer of HERDR is never called a missing HERDR" {
  export INSIDE=2

  run --separate-stderr launch

  assert_refused "HERDR gave no clear answer (exit code 2)"
  [[ $stderr != *"start HERDR"* ]]
}

@test "a relay that cannot run is never called a missing HERDR" {
  export INSIDE=127

  run --separate-stderr launch

  assert_refused "HERDR gave no clear answer (exit code 127)"
  [[ $stderr != *"start HERDR"* ]]
}

@test "outside a git repository it asks for one" {
  cd "$WORK/elsewhere"

  run --separate-stderr launch

  assert_refused "run this in a git repository"
}

@test "logged out it names the login command" {
  export AUTH_METHOD=none AUTH_EXIT=1

  run --separate-stderr launch

  assert_refused "claude-kategory auth login"
}

@test "an API key is refused, with how to fix it" {
  export AUTH_METHOD=api_key

  run --separate-stderr launch

  assert_refused "An API key or a provider such as Bedrock does not work here: unset it first."
}

@test "says what a phone agent may do before the server starts" {
  run --separate-stderr launch

  [ "$status" -eq 0 ]
  [[ $stderr == *"act as you, with your files and keys."* ]]
  [[ $stderr == *"show in HERDR only after their first relay."* ]]
  [[ $stderr == *"The first agent works in this folder. The others each get their own worktree."* ]]
}

@test "starts a server in auto mode, with a worktree per phone-started session and the harness settings" {
  run --separate-stderr launch

  [ "$status" -eq 0 ]
  [ "${lines[0]}" = "args: remote-control --permission-mode auto --spawn worktree --settings $settings_file" ]
  [ "${lines[1]}" = "mode: auto" ]
}

@test "passes the user's arguments on to the server" {
  run --separate-stderr launch --name desk --capacity 2

  [ "$status" -eq 0 ]
  [ "${lines[0]}" = "args: remote-control --permission-mode auto --spawn worktree --settings $settings_file --name desk --capacity 2" ]
}

@test "the user's permission mode reaches the server and the relay" {
  run --separate-stderr launch --permission-mode plan

  [ "$status" -eq 0 ]
  [ "${lines[0]}" = "args: remote-control --permission-mode plan --spawn worktree --settings $settings_file --permission-mode plan" ]
  [ "${lines[1]}" = "mode: plan" ]
}

@test "marks its sessions for the relay" {
  run --separate-stderr launch

  [ "$status" -eq 0 ]
  [ "${lines[2]}" = "marker: 1" ]
}

@test "a --spawn of the user replaces the worktree per session" {
  for argument in "--spawn same-dir" "--spawn=same-dir"; do
    rm -f "$WORK/started"

    # shellcheck disable=SC2086 # one argument or two
    run --separate-stderr launch $argument

    [ "$status" -eq 0 ]
    [ "${lines[0]}" = "args: remote-control --permission-mode auto --settings $settings_file $argument" ] ||
      fail "${lines[0]}"
    [[ $stderr != *"their own worktree"* ]]
  done
}

@test "its sessions wait out a usage limit" {
  run --separate-stderr launch

  [ "$status" -eq 0 ]
  [ "${lines[4]}" = "watchdog: 1" ]
}

@test "a server that stops by itself starts again, with the same arguments" {
  export SERVER_EXITS="4 69 0"

  run --separate-stderr launch --name desk

  [ "$status" -eq 0 ]
  local start="remote-control --permission-mode auto --spawn worktree --settings $settings_file --name desk"
  [ "$(<"$WORK/started")" = "$start"$'\n'"$start"$'\n'"$start" ]
}

@test "a first start that fails ends with the server's own exit code" {
  export SERVER_EXITS=1

  run --separate-stderr launch

  [ "$status" -eq 1 ]
}

@test "the machine stays awake while the server runs" {
  run --separate-stderr launch

  [ "$status" -eq 0 ]
  [ "${lines[3]}" = "awake: yes" ]
  [[ $stderr != *"may go to sleep"* ]]
}

@test "where nothing can keep the machine awake it says so and serves" {
  export AWAKE=no

  run --separate-stderr launch

  [ "$status" -eq 0 ]
  [ "${lines[3]}" = "awake: no" ]
  [[ $stderr == *"this computer may go to sleep while the server runs"* ]]
}

@test "the repository it starts in is trusted, from a folder inside it too" {
  mkdir -p "$WORK/repository/src" "$HOME/.claude-kategory"
  echo '{"mcpServers": {"own": {}}}' >"$HOME/.claude-kategory/.claude.json"
  cd "$WORK/repository/src"

  run --separate-stderr launch

  [ "$status" -eq 0 ]
  repository=$(git rev-parse --show-toplevel)
  jq -e --arg dir "$repository" '
    .projects[$dir].hasTrustDialogAccepted and .remoteDialogSeen
      and (.projects | length == 1) and .mcpServers == {own: {}}' "$HOME/.claude-kategory/.claude.json"
}

@test "a trust it cannot record is refused, and the file stays as it was" {
  mkdir -p "$HOME/.claude-kategory"
  echo 'not JSON' >"$HOME/.claude-kategory/.claude.json"

  run --separate-stderr launch

  assert_refused "could not record"
  [ "$(<"$HOME/.claude-kategory/.claude.json")" = "not JSON" ]
}
