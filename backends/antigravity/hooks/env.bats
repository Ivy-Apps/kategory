#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2030,SC2031,SC2312 # the commands expand in the agent's bash, each test is its own subshell, and a masked failure fails the assertion around it

load ../../../tools/shell-check/test_helper

own=11111111-1111-4111-8111-111111111111
root=22222222-2222-4222-8222-222222222222
launch=33333333-3333-4333-8333-333333333333
other=44444444-4444-4444-8444-444444444444

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" XDG_STATE_HOME="$BATS_TEST_TMPDIR/state"
  export ANTIGRAVITY_CONVERSATION_ID=$own ANTIGRAVITY_ROOT_CONVERSATION_ID=$root
  export KATEGORY_LAUNCH_ID=$launch
  unset STATE_SESSION
  answered "$XDG_STATE_HOME" "$launch"
}

# A hook of launch $2 has answered, with the state home $1.
answered() {
  mkdir -p "$1/kategory-antigravity/launches"
  printf %s "$2" >"$1/kategory-antigravity/launches/$own"
}

# The command $1 as agy runs it.
agent_runs() { BASH_ENV="$BATS_TEST_DIRNAME/env.sh" bash -c "$1"; }

assert_refused() {
  run --separate-stderr agent_runs 'echo ran'
  [ "$status" -eq 97 ]
  [ "$output" = "" ]
  # shellcheck disable=SC2154 # run sets it
  [[ "$stderr" == "kategory: command not run, $1"* ]]
}

@test "after a hook of this launch, a command runs with the root conversation as its session" {
  run agent_runs 'echo "$STATE_SESSION"'

  [ "$status" -eq 0 ]
  [ "$output" = "$root" ]
}

@test "a nested bash keeps the session it is given" {
  run agent_runs 'STATE_SESSION=mine bash -c "echo \$STATE_SESSION \${BASH_ENV-none}"'

  [ "$output" = "mine none" ]
}

@test "the command sees no other change to its shell" {
  # BASH_* and the like differ by how bash was started, not by env.sh.
  local shell='set +o; shopt; declare -F; declare -p | sed -nE "s/^declare -[^ ]+ ([A-Za-z_0-9]+).*/\1/p" | grep -vxE "BASH_.*|_|PIPESTATUS"'
  bash -c "$shell" >"$BATS_TEST_TMPDIR/plain"

  agent_runs "$shell" >"$BATS_TEST_TMPDIR/agent"

  run diff "$BATS_TEST_TMPDIR/plain" "$BATS_TEST_TMPDIR/agent"
  [ "$(grep '^[<>]' <<<"$output")" = "> STATE_SESSION" ]
}

@test "a strict shell runs too" {
  run env BASH_ENV="$BATS_TEST_DIRNAME/env.sh" bash -euo pipefail -c 'echo ran'

  [ "$status" -eq 0 ]
  [ "$output" = ran ]
}

@test "outside an agent's command nothing is checked and BASH_ENV stays" {
  unset ANTIGRAVITY_CONVERSATION_ID KATEGORY_LAUNCH_ID

  run agent_runs 'echo "$BASH_ENV ${STATE_SESSION-none}"'

  [ "$status" -eq 0 ]
  [ "$output" = "$BATS_TEST_DIRNAME/env.sh none" ]
}

@test "with no hook answer, or one of another launch, a command is refused" {
  answered "$XDG_STATE_HOME" "$other"
  assert_refused "no hook has answered since agy was launched"

  rm -r "$XDG_STATE_HOME"
  assert_refused "no hook has answered in this conversation"
}

@test "a missing or malformed launch id is refused, even when both are the same" {
  answered "$XDG_STATE_HOME" ""
  unset KATEGORY_LAUNCH_ID
  assert_refused "KATEGORY_LAUNCH_ID is not a UUID"

  answered "$XDG_STATE_HOME" same
  export KATEGORY_LAUNCH_ID=same
  assert_refused "KATEGORY_LAUNCH_ID is not a UUID"
}

@test "a conversation id that is no UUID is refused before it names a file" {
  export ANTIGRAVITY_CONVERSATION_ID="../launches/$own"
  assert_refused "the conversation id is not a UUID"
}

@test "a command with no root conversation is refused" {
  unset ANTIGRAVITY_ROOT_CONVERSATION_ID
  assert_refused "the root conversation id is not a UUID"
}

@test "an empty or relative XDG_STATE_HOME falls back to HOME" {
  answered "$HOME/.local/state" "$launch"
  local value
  for value in "" relative; do
    export XDG_STATE_HOME=$value
    run agent_runs 'echo ran'
    [ "$output" = ran ]
  done
}

@test "no absolute state home is refused" {
  export XDG_STATE_HOME=relative HOME=relative
  assert_refused "neither XDG_STATE_HOME nor HOME is an absolute path"
}
