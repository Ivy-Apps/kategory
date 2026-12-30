#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2030,SC2031,SC2154 # a stub's body expands when the stub runs, each test sets its own world, and bats sets stderr
# remote-control.sh inside the whole claude-kategory-rc wrapper, with the real
# git and jq. claude, the relay and caffeinate are stand-ins: no login and no
# Mac here.

load ../../../tools/shell-check/test_helper

# A HERDR tab, a git repository and a claude.ai login: each refusal's test
# takes one of them away.
setup() {
  export WORK="$BATS_TEST_TMPDIR"
  export HOME="$WORK/home" GIT_CEILING_DIRECTORIES="$WORK"
  mkdir -p "$HOME"
  unset HERDR_PANE_ID AGENT_RELAY CLAUDE_RELAY_REMOTE_CONTROL

  export store_dir="$WORK/store"
  local files="$store_dir/files"
  mkdir -p "$files/skills/engineer" "$files/agents"
  echo role >"$files/agents/checker.md"
  echo instructions >"$files/CLAUDE.md"
  echo '{}' >"$files/settings.json"

  export claude_bin=claude runtime_path="$WORK/runtime" config_dir=.claude-kategory
  export skills_dir="$files/skills" agents_dir="$files/agents"
  export instructions_file="$files/CLAUDE.md" settings_file="$files/settings.json"
  declare -gA secret_files=()
  declare -ga keep_awake=()

  stub claude-kategory-relay '[ "$*" = inside ] && exit "$INSIDE"'
  # `auth status` answers as Claude Code does. Anything else is the start.
  stub claude '
    if [ "$*" = "auth status" ]; then
      printf "{\"authMethod\": \"%s\"}\n" "$AUTH_METHOD"
      exit "$AUTH_EXIT"
    fi
    printf "%s\n" "$*" >"$WORK/started"
    printf "%s\n" "args: $*" "mode: $CLAUDE_RELAY_PERMISSION_MODE" "marker: $CLAUDE_RELAY_REMOTE_CONTROL"
    exit "$SERVER_EXIT"'
  export INSIDE=0 AUTH_METHOD=claude.ai AUTH_EXIT=0 SERVER_EXIT=0

  mkdir "$WORK/repository" "$WORK/elsewhere"
  git init --quiet "$WORK/repository"
  cd "$WORK/repository" || return
}

# The whole wrapper, in the order default.nix splices its fragments.
launch() {
  {
    declare -p secret_files keep_awake
    echo "source '$BATS_TEST_DIRNAME/permission-mode.sh'"
    echo "source '$BATS_TEST_DIRNAME/relay-host.sh'"
    echo "source '$BATS_TEST_DIRNAME/../link/replace.sh'"
    echo "source '$BATS_TEST_DIRNAME/link.sh'"
    echo "source '$BATS_TEST_DIRNAME/remote-control.sh'"
    echo "source '$BATS_TEST_DIRNAME/../load/load.sh'"
  } >"$WORK/wrapper"
  bash -euo pipefail "$WORK/wrapper" "$@"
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
}

@test "starts a server in auto mode, with a worktree per session and the harness settings" {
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

@test "ends with the server's own exit code" {
  export SERVER_EXIT=4

  run --separate-stderr launch

  [ "$status" -eq 4 ]
}

# Apple's caffeinate forks its watcher and execs the program in the parent:
# https://github.com/apple-oss-distributions/PowerManagement/blob/main/caffeinate/caffeinate.c
@test "under caffeinate it is the same server with the same exit code" {
  stub caffeinate '
    [ "$1 $2" = "-i -s" ] || exit 64
    shift 2
    exec "$@"'
  keep_awake=(caffeinate -i -s)
  export SERVER_EXIT=4

  run --separate-stderr launch --name desk

  [ "$status" -eq 4 ]
  [ "${lines[0]}" = "args: remote-control --permission-mode auto --spawn worktree --settings $settings_file --name desk" ]
}
