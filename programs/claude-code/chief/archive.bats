#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs, and a masked failure fails the assertion around it
# chief archive and chief close-issue, assembled as default.nix splices them.
# Doubles for what is outside them: `state` answers `chief archive <run>` with
# $DECIDED, and claude-sessions reads the processes of the session from
# $PROCESSES, a JSON row each, those still running, and `waits` from $WAITS.
# Both record their calls. The processes are real ones each test starts.

load ../../shell-check/test_helper

session=11111111-aaaa-4aaa-8aaa-111111111111
other=22222222-bbbb-4bbb-8bbb-222222222222
idle='{"kind":"idle"}'

setup() {
  export WORK="$BATS_TEST_TMPDIR"
  export HOME="$WORK/home" XDG_STATE_HOME="$WORK/state-home" CALLS="$WORK/calls"
  export DECIDED="$WORK/decided.json" PROCESSES="$WORK/processes" WAITS="$WORK/waits"
  mkdir -p "$HOME" "$PROCESSES"
  : >"$CALLS"
  : >"$WAITS"
  processes=()
  decides .

  stub state 'echo "state $*" >>"$CALLS"
[ ! -e /dev/fd/9 ] || echo "state holds the lock" >>"$CALLS"
case "$*" in
  *--ended*) echo "archived, $5" ;;
  "chief archive"*) cat "$DECIDED" ;;
  *) echo "kernel: $*" ;;
esac'
  # $CANNOT_TELL names the call that exits 2: waits, alive, or alive-after for
  # the read once a process was ended.
  stub claude-sessions 'echo "claude-sessions $*" >>"$CALLS"
if [ "$1" = waits ]; then
  cat "$WAITS"
  [ "${CANNOT_TELL-}" != waits ] || exit 2
  exit 0
fi
found=1
for row in "$PROCESSES"/*; do
  [ -e "$row" ] || continue
  if kill -0 "${row##*/}" 2>/dev/null; then cat "$row"; found=0
  elif [ "${CANNOT_TELL-}" = alive-after ]; then exit 2; fi
done
[ "${CANNOT_TELL-}" != alive ] || exit 2
exit "$found"'
}

# A process a test did not end would outlive the suite.
teardown() {
  [ "${#processes[@]}" -eq 0 ] || kill -KILL "${processes[@]}" 2>/dev/null || true
}

# decides <jq filter>: what the kernel answers, a pass changed by the filter.
decides() {
  jq -n --arg session "$session" \
    '{session: $session, unfinished: false, refuse_if_live: null} | '"$1" >"$DECIDED"
}

# runs <activity> [signals ignored]: a process of the session, doing <activity>.
# Job control, so it does not ignore SIGINT as a background process does.
runs() {
  local ready="$WORK/ready-${#processes[@]}"
  set -m
  bash -c 'trap "" $2; : >"$1"; exec sleep 600' _ "$ready" "${2-}" >/dev/null 2>&1 3>&- &
  process=$!
  set +m
  # So bash prints nothing of its end.
  disown "$process"
  processes+=("$process")
  wait_for "$ready"
  jq -nc --arg session "$session" --argjson pid "$process" --argjson activity "$1" \
    '{sessionId: $session, pid: $pid, activity: $activity}' >"$PROCESSES/$process"
}

# asks_in_text <session>: its row in `waits`.
asks_in_text() {
  jq -nc --arg session "$1" \
    '{sessionId: $session, pid: 1, cwd: "/", wait: {kind: "question", line: "Which one?"}}' >"$WAITS"
}

# The assembled script, its settings as default.nix's toShellVars writes them.
chief() {
  {
    echo "claude=(claude) end_seconds=${end_seconds:-10} lock_seconds=${lock_seconds:-5}"
    echo "source '$BATS_TEST_DIRNAME/../relay/trust.sh'"
    echo "source '$BATS_TEST_DIRNAME/../relay/session.sh'"
    echo "source '$BATS_TEST_DIRNAME/archive.sh'"
    echo "source '$BATS_TEST_DIRNAME/chief.sh'"
    echo 'main "$@"'
  } >"$WORK/chief"
  timeout 60 bash -euo pipefail "$WORK/chief" "$@"
}

# archived <how>: exit 0 with the kernel's one line, told how the session ended.
archived() {
  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
  [ "$output" = "archived, $1" ] || fail "stdout: $output"
}

# stopped <exit> <words>: that exit, with the words and a fix, nothing unlocked.
stopped() {
  [ "$status" -eq "$1" ] || fail "exit $status: $output $stderr"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == *"$2"*"fix: "* ]] || fail "no reason or no fix: $stderr"
  ! grep -q -- '--ended' "$CALLS" || fail_showing "$CALLS" "the kernel was told of an end"
}

# refused <words>: exit 2 as `stopped` tells it, and every process still runs.
refused() {
  stopped 2 "$1"
  local pid
  for pid in "${processes[@]}"; do
    kill -0 "$pid" || fail "process $pid was ended"
  done
}

@test "an idle session is ended by SIGINT, and the kernel told only once it is gone" {
  runs "$idle"

  run --separate-stderr chief archive abc123

  archived interrupted
  ! kill -0 "$process" 2>/dev/null || fail "the process still runs"
  diff - "$CALLS" <<END || fail "not these calls in this order"
state chief archive abc123
claude-sessions alive $session
claude-sessions alive $session
state chief archive abc123 --ended interrupted
END
}

@test "a session that needed SIGTERM is told as terminated" {
  runs "$idle" INT

  end_seconds=2 run --separate-stderr chief archive abc123

  archived terminated
}

@test "a session that ignores both signals fails the archive, and nothing is unlocked" {
  runs "$idle" "INT TERM"

  end_seconds=1 run --separate-stderr chief archive abc123

  stopped 1 "session $session did not end"
  [[ "$stderr" == *"process $process"* ]] || fail "$stderr"
}

@test "every process of the session is ended" {
  runs "$idle"
  runs "$idle"

  run --separate-stderr chief archive abc123

  archived interrupted
  local pid
  for pid in "${processes[@]}"; do
    ! kill -0 "$pid" 2>/dev/null || fail "process $pid still runs"
  done
}

@test "one process that is not idle keeps every process of the session" {
  runs "$idle"
  runs '{"kind":"busy"}'

  run --separate-stderr chief archive abc123

  refused "session $session is not idle but busy"
}

@test "a session that is busy, starting or has a background shell is refused" {
  local activity
  for activity in busy starting shell; do
    # Its own set of processes, so the case before it leaves none.
    export PROCESSES="$WORK/$activity"
    mkdir "$PROCESSES"
    runs "{\"kind\":\"$activity\"}"

    run --separate-stderr chief archive abc123

    refused "session $session is not idle but $activity"
  done
}

@test "a session at a dialog is refused, the dialog named" {
  runs '{"kind":"waiting","for":"permission prompt"}'

  run --separate-stderr chief archive abc123

  refused "session $session is not idle but waiting for: permission prompt"
}

@test "a session nobody can tell about is refused, to be tried again" {
  runs "$idle"

  CANNOT_TELL=alive run --separate-stderr chief archive abc123

  refused "cannot tell whether session $session still runs"
  [[ "$stderr" == *"run the same command again"* ]] || fail "$stderr"
}

@test "a session not known to be gone after its end fails the archive, and nothing is unlocked" {
  runs "$idle"

  CANNOT_TELL=alive-after run --separate-stderr chief archive abc123

  stopped 1 "not known to be gone"
}

@test "a session already gone is told as gone" {
  run --separate-stderr chief archive abc123

  archived gone
}

@test "work still open refuses while the session lives, in the kernel's words" {
  decides '.refuse_if_live = "still at work: child run x"'
  runs "$idle"

  run --separate-stderr chief archive abc123

  refused "session $session is still at work: child run x"
}

@test "work still open refuses nothing once the session is gone" {
  decides '.refuse_if_live = "still at work: child run x"'

  run --separate-stderr chief archive abc123

  archived gone
}

@test "an unfinished run's session that asks in its text is refused with its question" {
  decides '.unfinished = true'
  runs "$idle"
  asks_in_text "$session"

  run --separate-stderr chief archive abc123

  refused "session $session waits on an answer: Which one?"
}

@test "an unfinished run's session that asks nothing is ended, whatever another one asks" {
  decides '.unfinished = true'
  runs "$idle"
  asks_in_text "$other"

  run --separate-stderr chief archive abc123

  archived interrupted
}

@test "a finished run's session is not held by a question in its last text" {
  runs "$idle"
  asks_in_text "$session"

  run --separate-stderr chief archive abc123

  archived interrupted
}

@test "no telling who waits refuses an unfinished run's session that lives" {
  decides '.unfinished = true'
  runs "$idle"

  CANNOT_TELL=waits run --separate-stderr chief archive abc123

  refused "cannot tell whether session $session waits"
}

@test "no telling who waits refuses nothing once the session is gone" {
  decides '.unfinished = true'

  CANNOT_TELL=waits run --separate-stderr chief archive abc123

  archived gone
}

@test "the kernel's refusal ends the archive with its exit and words" {
  runs "$idle"
  stub state 'echo "not chief" >&2; exit 2'

  run --separate-stderr chief archive abc123

  [ "$status" -eq 2 ] || fail "exit $status"
  [ "$stderr" = "not chief" ] || fail "$stderr"
  [ ! -s "$CALLS" ] || fail_showing "$CALLS" "it went on"
  kill -0 "$process" || fail "the process was ended"
}

@test "an answer without a field, or of another shape, ends nothing" {
  runs "$idle"
  local broken
  for broken in 'del(.session)' '.session = "a b"' '.unfinished = "no"' 'del(.refuse_if_live)' '.refuse_if_live = ""'; do
    decides "$broken"
    run --separate-stderr chief archive abc123
    stopped 1 "no answer this chief can read"
    kill -0 "$process" || fail "$broken: the process was ended"
  done
}

@test "archive takes one run alone, so nobody tells the kernel of an end but this script" {
  run --separate-stderr chief archive abc123 --ended gone

  refused "archive takes one run"
  [ ! -s "$CALLS" ] || fail_showing "$CALLS" "the kernel was asked"
}

@test "close-issue passes its flags to the kernel as they are, and prints its line" {
  run --separate-stderr chief close-issue a/b#1 --reason completed --why "two  words"

  [ "$status $output" = "0 kernel: chief close-issue a/b#1 --reason completed --why two  words" ] ||
    fail "$status $output $stderr"
}

@test "the kernel's refusal ends close-issue with its exit and words" {
  stub state 'echo "not chief" >&2; exit 2'

  run --separate-stderr chief close-issue a/b#1 --reason completed --why "done"

  [ "$status$output $stderr" = "2 not chief" ] || fail "$status $output $stderr"
}

@test "both wait for the lock, and are refused while a start keeps it" {
  mkdir -p "$XDG_STATE_HOME/chief"
  exec 8>"$XDG_STATE_HOME/chief/start.lock"
  flock 8

  local verb
  for verb in archive close-issue; do
    lock_seconds=0 run --separate-stderr chief "$verb" abc123 8>&-
    refused "another chief start still runs"
  done
  [ ! -s "$CALLS" ] || fail_showing "$CALLS" "the kernel was asked"
}

@test "the lock is held while the session is read, and the kernel does not get it" {
  stub claude-sessions 'flock -n "$XDG_STATE_HOME/chief/start.lock" true && echo "the lock was free" >>"$CALLS"
exit 1'

  chief archive abc123
  chief close-issue a/b#1

  ! grep -qE 'the lock was free|holds the lock' "$CALLS" || fail_showing "$CALLS" "the lock"
}

@test "--help of either prints the kernel's, without the lock" {
  stub state 'echo "help: $*"'
  local verb
  for verb in archive close-issue; do
    run --separate-stderr chief "$verb" --help
    [ "$status $output" = "0 help: chief $verb --help" ] || fail "$status $output $stderr"
  done
  [ ! -e "$XDG_STATE_HOME/chief" ] || fail "the lock was taken"
}

@test "an unknown command prints the usage on stderr, exit 2" {
  run --separate-stderr chief stop

  [ "$status" -eq 2 ] || fail "exit $status"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == "usage: chief archive "* ]] || fail "$stderr"
}
