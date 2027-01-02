#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2030,SC2031,SC2312 # a fake's body expands when it runs, each test is its own subshell, and a masked failure fails the assertion around it
# antigravity-wake, assembled as wake.nix splices it. Fakes are `state`, which
# knows one run, of the lead in its folder, `agy` and `sleep`. The kernel's own
# clock is tested in Run.WakeSpec.

load ../../../tools/shell-check/test_helper

lead=11111111-1111-4111-8111-111111111111
launch=33333333-3333-4333-8333-333333333333
reminder=$'No run event for 31m.\nRun state next.'

setup() {
  export WORK="$BATS_TEST_TMPDIR" XDG_STATE_HOME="$BATS_TEST_TMPDIR/state-home"
  export lead reminder ARM_EXIT=0 CHECK_EXIT=2
  export address=$XDG_STATE_HOME/kategory-antigravity/addresses/$launch
  unset KATEGORY_WAKE
  mkdir -p "$WORK/repo" "${address%/*}" "$XDG_STATE_HOME/kategory-antigravity/launches"
  printf 'ANTIGRAVITY_LS_ADDRESS=127.0.0.1:4242\nANTIGRAVITY_CSRF_TOKEN=token\n' >"$address"
  printf %s "$launch" >"$XDG_STATE_HOME/kategory-antigravity/launches/$lead"
  : >"$WORK/calls"
  cd "$WORK/repo" || return

  # A check that wakes is the only one that does, as it restarts the clock.
  stub state '[ "$STATE_SESSION $PWD" = "$lead $WORK/repo" ] || exit 1
echo "$*" >>"$WORK/calls"
case "$*" in
  "wake arm") echo "wake armed"; exit "$ARM_EXIT" ;;
  "wake check")
    echo "wake checked"
    [ "$CHECK_EXIT" != 2 ] || mkdir "$WORK/woken" 2>/dev/null || exit 0
    echo "$reminder" >&2
    exit "$CHECK_EXIT" ;;
  *) exit 1 ;;
esac'
  stub sleep 'echo "sleep $*" >>"$WORK/calls"
[ ! -e "$WORK/agy-ends" ] || rm "$address"'
  stub agy '[ "$1 $2 $ANTIGRAVITY_CSRF_TOKEN" = "agentapi send-message token" ] || exit 1
printf "%s: %s\n" "$3" "$4" >>"$WORK/inbox"'

  {
    echo 'state=state sleep_seconds=1860'
    printf 'source %q\n' "$BATS_TEST_DIRNAME/message.sh" "$BATS_TEST_DIRNAME/wake.sh"
    echo 'main "$@"'
  } >"$WORK/antigravity-wake"
  script_on_path antigravity-wake "$WORK/antigravity-wake"
}

# The program's calls in order, on one line.
calls() { paste -sd , "$WORK/calls"; }

assert_sleeps_on() {
  run antigravity-wake "$launch" "$lead"
  [ "$status" -eq 0 ]
  [ ! -e "$WORK/inbox" ] || fail "the lead was woken"
}

@test "a lead that stopped too early gets the kernel's reminder after the sleep" {
  run antigravity-wake "$launch" "$lead"

  [ "$status" -eq 0 ]
  [ "$(cat "$WORK/inbox")" = "$lead: $reminder" ]
  [ "$(calls)" = "wake arm,sleep 1860,wake check" ]
}

@test "a lead the kernel lets sleep gets nothing" {
  CHECK_EXIT=0 assert_sleeps_on
}

@test "a check that fails wakes nobody" {
  CHECK_EXIT=1 assert_sleeps_on
}

@test "with no live run it ends before the sleep" {
  ARM_EXIT=1 assert_sleeps_on
  [ "$(calls)" = "wake arm" ]
}

@test "once agy has ended the kernel is not asked, so the wake is not spent" {
  touch "$WORK/agy-ends"
  assert_sleeps_on
  [ "$(calls)" = "wake arm,sleep 1860" ]
}

@test "two sleepers of one lead wake it once" {
  antigravity-wake "$launch" "$lead" 3>&- &
  antigravity-wake "$launch" "$lead"
  wait "$!"

  [ "$(grep -c "^$lead: " "$WORK/inbox")" -eq 1 ]
  [ "$(grep -c "wake check" "$WORK/calls")" -eq 2 ]
}

@test "KATEGORY_WAKE=off ends it before it asks the kernel" {
  KATEGORY_WAKE=off assert_sleeps_on
  [ "$(calls)" = "" ]
}

@test "any other KATEGORY_WAKE leaves the wake on" {
  KATEGORY_WAKE=OFF run antigravity-wake "$launch" "$lead"

  [ "$status" -eq 0 ]
  [ -e "$WORK/inbox" ]
}
