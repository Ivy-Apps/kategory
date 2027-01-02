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
  export ANTIGRAVITY_LS_ADDRESS=127.0.0.1:4242 ANTIGRAVITY_CSRF_TOKEN=a-token
  addresses=$XDG_STATE_HOME/kategory-antigravity/addresses
  unset STATE_SESSION
  answered "$XDG_STATE_HOME" "$launch"
}

# A hook of launch $2 has answered, with the state home $1.
answered() {
  mkdir -p "$1/kategory-antigravity/launches"
  printf %s "$2" >"$1/kategory-antigravity/launches/$own"
}

# What a script that sources the saved address gets.
saved() {
  env -u ANTIGRAVITY_LS_ADDRESS -u ANTIGRAVITY_CSRF_TOKEN bash -euc \
    '. "$1"; printf "<%s><%s>" "$ANTIGRAVITY_LS_ADDRESS" "$ANTIGRAVITY_CSRF_TOKEN"' _ "$addresses/$launch"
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
  local shell='umask; set +o; shopt; declare -F; declare -p | sed -nE "s/^declare -[^ ]+ ([A-Za-z_0-9]+).*/\1/p" | grep -vxE "BASH_.*|_|PIPESTATUS"'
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

@test "the first command of a launch saves agy's address, for the user only" {
  umask 022

  agent_runs :

  [ "$(saved)" = "<127.0.0.1:4242><a-token>" ]
  [ "$(find "$addresses" -type f -perm 600)" = "$addresses/$launch" ]
  [ "$(find "$addresses" -type d -perm 700)" = "$addresses" ]
}

@test "a saved address survives a source, whatever it holds" {
  local value
  for value in "it's" 'a "b" \c' '$(touch pwned) `touch pwned` $HOME' 'a; touch pwned #' '* {a,b} ~' $'two\nlines\t' ' é '; do
    rm -rf "$addresses"
    export ANTIGRAVITY_LS_ADDRESS=$value ANTIGRAVITY_CSRF_TOKEN="$value$value"

    agent_runs :

    [ "$(cd "$BATS_TEST_TMPDIR" && saved)" = "<$value><$value$value>" ] || fail "$value"
  done
  [ ! -e "$BATS_TEST_TMPDIR/pwned" ]
}

@test "a later command of the launch keeps the saved address" {
  agent_runs :

  ANTIGRAVITY_CSRF_TOKEN=another agent_runs :

  [ "$(saved)" = "<127.0.0.1:4242><a-token>" ]
}

@test "with half an address nothing is saved and the command runs" {
  local missing
  for missing in ANTIGRAVITY_LS_ADDRESS ANTIGRAVITY_CSRF_TOKEN; do
    run --separate-stderr env -u "$missing" BASH_ENV="$BATS_TEST_DIRNAME/env.sh" bash -c 'echo ran'

    [ "$status $output$stderr" = "0 ran" ]
    [ ! -e "$addresses" ]
  done
}

@test "a refused command saves nothing" {
  answered "$XDG_STATE_HOME" "$other"

  assert_refused "no hook has answered since agy was launched"

  [ ! -e "$addresses" ]
}

@test "a save that fails is silent, leaves no file and the command runs" {
  export seen="$BATS_TEST_TMPDIR/seen"
  stub mv 'echo "${BASH_ENV-none}" >>"$seen"; echo "mv: no" >&2; exit 1'
  # -p reads no BASH_ENV. Without it, an env.sh that passes BASH_ENV on would run
  # this mv from within mv, without end.
  sed -i.bak '1s/$/ -p/' "$BATS_TEST_TMPDIR/bin/mv"

  run --separate-stderr agent_runs 'echo ran'
  [ "$status $output$stderr" = "0 ran" ]
  [ "$(cat "$seen")" = none ]
  [ "$(find "$addresses" -type f)" = "" ]

  rmdir "$addresses"
  touch "$addresses"
  run --separate-stderr agent_runs 'echo ran'
  [ "$status $output$stderr" = "0 ran" ]
}
