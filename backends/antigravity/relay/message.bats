#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2030,SC2031,SC2312 # the fake's body expands when it runs, each test is its own subshell, and a masked failure fails the assertion around it
# tell_lead with the address the real env.sh saved. Fake is agy, which takes a
# message only with the address and token of the one that runs, as the real one
# does, and like it takes any conversation.

load ../../../tools/shell-check/test_helper

lead=11111111-1111-4111-8111-111111111111
launch=33333333-3333-4333-8333-333333333333
other=44444444-4444-4444-8444-444444444444
token='a $(token) of "agy"'

setup() {
  export WORK="$BATS_TEST_TMPDIR" XDG_STATE_HOME="$BATS_TEST_TMPDIR/state"
  store=$XDG_STATE_HOME/kategory-antigravity
  printf %s "127.0.0.1:4242 $token" >"$WORK/running"
  stub agy 'printf "%s\n" "$@" >"$WORK/args"
env >"$WORK/env"
if [ "${ANTIGRAVITY_LS_ADDRESS-} ${ANTIGRAVITY_CSRF_TOKEN-}" != "$(cat "$WORK/running")" ]; then
  echo "{\"error\":\"code = Unavailable\"}"
  exit 1
fi
[ "$1 $2 $#" = "agentapi send-message 4" ] || exit 1
printf "%s: %s" "$3" "$4" >"$WORK/inbox"
echo "{\"response\":{}}"'
  # shellcheck source=backends/antigravity/relay/message.sh
  source "$BATS_TEST_DIRNAME/message.sh"

  answered "$launch"
  ANTIGRAVITY_CONVERSATION_ID=$lead ANTIGRAVITY_ROOT_CONVERSATION_ID=$lead KATEGORY_LAUNCH_ID=$launch \
    ANTIGRAVITY_LS_ADDRESS=127.0.0.1:4242 ANTIGRAVITY_CSRF_TOKEN=$token \
    BASH_ENV="$BATS_TEST_DIRNAME/../hooks/env.sh" bash -c :
}

# A hook of launch $1 was the last to answer in the lead's conversation.
answered() {
  mkdir -p "$store/launches"
  printf %s "$1" >"$store/launches/$lead"
}

assert_not_sent() {
  run tell_lead "$launch" "$lead" hello
  [ "$status" -eq 1 ]
  [ ! -e "$WORK/inbox" ]
}

@test "a message reaches the conversation whole" {
  local text=$'--Run "state next".\nIt\'s $(late).'

  run --separate-stderr tell_lead "$launch" "$lead" "$text"

  [ "$status" -eq 0 ]
  [ "$output" = "" ]
  [ "$(cat "$WORK/inbox")" = "$lead: $text" ]
}

@test "agy gets no other value of the caller's agy, and no token in its arguments" {
  export ANTIGRAVITY_CONVERSATION_ID=$other ANTIGRAVITY_AGENT=1

  tell_lead "$launch" "$lead" hello

  [ "$(grep -o '^ANTIGRAVITY_[A-Z_]*' "$WORK/env" | sort | paste -sd ' ' -)" = "ANTIGRAVITY_CSRF_TOKEN ANTIGRAVITY_LS_ADDRESS" ]
  ! grep -qF "$token" "$WORK/args" || fail "the token is in the arguments"
}

@test "the caller does not get the token" {
  tell_lead "$launch" "$lead" hello

  [ "${ANTIGRAVITY_CSRF_TOKEN-none} ${ANTIGRAVITY_LS_ADDRESS-none}" = "none none" ]
}

@test "a conversation that is not this agy's gets nothing" {
  answered "$other"
  assert_not_sent

  rm "$store/launches/$lead"
  assert_not_sent
}

@test "with no saved address nothing is sent" {
  rm "$store/addresses/$launch"

  # The caller's own agy is another one.
  ANTIGRAVITY_LS_ADDRESS=127.0.0.1:4242 ANTIGRAVITY_CSRF_TOKEN=$token assert_not_sent
}

@test "an agy that has ended gets nothing" {
  printf %s "127.0.0.1:1 another" >"$WORK/running"
  assert_not_sent
}
