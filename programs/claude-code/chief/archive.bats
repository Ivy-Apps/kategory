#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs, and a masked failure fails the assertion around it
# chief archive, assembled as default.nix splices it. Doubles for what is
# outside it: `state` answers `chief archive <run>` with
# $DECIDED, and claude-sessions reads the processes of the session from
# $PROCESSES, a JSON row each, those still running, and `live` from $LIVE.
# Both record their calls. The processes are real ones each test starts.

load ../../shell-check/test_helper

session=11111111-aaaa-4aaa-8aaa-111111111111
other=22222222-bbbb-4bbb-8bbb-222222222222
idle='{"kind":"idle"}'

setup() {
  export WORK="$BATS_TEST_TMPDIR"
  export HOME="$WORK/home" XDG_STATE_HOME="$WORK/state-home" CALLS="$WORK/calls"
  export DECIDED="$WORK/decided.json" PROCESSES="$WORK/processes" LIVE="$WORK/live.json"
  export CLAUDE_CONFIG_DIR="$WORK/config"
  mkdir -p "$HOME" "$PROCESSES" "$CLAUDE_CONFIG_DIR"
  : >"$CALLS"
  echo '{"root":"/config","sessions":[]}' >"$LIVE"
  processes=()
  decides .

  stub state 'echo "state $*" >>"$CALLS"
[ ! -e /dev/fd/9 ] || echo "state holds the lock" >>"$CALLS"
case "$*" in
  *--ended*) echo "archived, $5" ;;
  *) cat "$DECIDED" ;;
esac'
  # $CANNOT_TELL names the call with a doubt: live, alive, or alive-after for
  # the read once a process was ended. As the real one, `alive` exits 2 on it,
  # but 0 beside a process it can tell, the doubt on stderr alone.
  stub claude-sessions 'echo "claude-sessions $*" >>"$CALLS"
if [ "$1" = live ]; then
  cat "$LIVE"
  [ "${CANNOT_TELL-}" != live ] || exit 2
  exit 0
fi
found=1 doubt=
[ "${CANNOT_TELL-}" != alive ] || doubt=yes
for row in "$PROCESSES"/*; do
  [ -e "$row" ] || continue
  if kill -0 "${row##*/}" 2>/dev/null; then cat "$row"; found=0
  elif [ "${CANNOT_TELL-}" = alive-after ]; then doubt=yes; fi
done
[ -n "$doubt" ] || exit "$found"
echo "claude-sessions: 1.json: unknown status" >&2
[ "$found" -eq 0 ] || exit 2'
}

# A process a test did not end would outlive the suite.
teardown() {
  [ "${#processes[@]}" -eq 0 ] || kill -KILL "${processes[@]}" 2>/dev/null || true
}

# decides <jq filter>: what the kernel answers, a pass changed by the filter.
decides() {
  jq -n --arg session "$session" \
    '{session: $session, unfinished: false, refuse_if_live: null, transcript: null, harness: "claude-code"} | '"$1" >"$DECIDED"
}

# refuses_the_end: the kernel passes the run, then refuses its --ended.
refuses_the_end() {
  stub state 'case "$*" in
  *--ended*) echo "taken over" >&2; exit 2 ;;
  *) cat "$DECIDED" ;;
esac'
}

# one_left: one process of the session still runs.
one_left() {
  local pid alive=0
  for pid in "${processes[@]}"; do
    ! kill -0 "$pid" 2>/dev/null || alive=$((alive + 1))
  done
  [ "$alive" -eq 1 ] || fail "$alive processes still run"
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

# is_live <session> <fields>: the one session `live` lists, doing what they say.
is_live() {
  jq -nc --arg session "$1" --argjson fields "$2" \
    '{root: "/config", sessions: [{sessionId: $session, cwd: "/"} + $fields]}' >"$LIVE"
}

# asks_in_text <session>: its last turn is over and ended on a question.
asks_in_text() {
  is_live "$1" '{"activity":{"kind":"idle"},"question":"Which one?"}'
}

# The assembled script, its settings as default.nix's toShellVars writes them.
chief() {
  {
    echo "sessions_program=/store/claude-sessions"
    echo "claude=(claude) end_seconds=${end_seconds:-10} lock_seconds=${lock_seconds:-5}"
    echo "source '$BATS_TEST_DIRNAME/../relay/trust.sh'"
    echo "source '$BATS_TEST_DIRNAME/../relay/session.sh'"
    echo "source '$BATS_TEST_DIRNAME/archive.sh'"
    echo "source '$BATS_TEST_DIRNAME/admin.sh'"
    echo "source '$BATS_TEST_DIRNAME/chief.sh'"
    echo 'main "$@"'
  } >"$WORK/chief"
  timeout 60 bash -euo pipefail "$WORK/chief" "$@"
}

# archived <how>: exit 0 with one line: the kernel's, told how the session ended,
# then the way back to it.
archived() {
  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
  [ "$output" = "archived, $1; to open the session again, in its folder: claude --resume $session" ] || fail "stdout: $output"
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
state chief archive abc123 --ended interrupted --session $session
END
}

@test "a session that needed SIGTERM is told as terminated, and that the phone may still list it" {
  runs "$idle" INT

  end_seconds=2 run --separate-stderr chief archive abc123

  archived "terminated; the phone may still list it"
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

@test "a process that took up work while another was ending is not ended" {
  runs "$idle"
  runs "$idle"
  # Each process is busy once one of them is gone.
  stub claude-sessions 'kind=idle
for row in "$PROCESSES"/*; do
  kill -0 "${row##*/}" 2>/dev/null || kind=busy
done
for row in "$PROCESSES"/*; do
  ! kill -0 "${row##*/}" 2>/dev/null || jq -c --arg kind "$kind" ".activity.kind = \$kind" "$row"
done'

  run --separate-stderr chief archive abc123

  # Not 2, which says nothing was done.
  stopped 1 "a process of session $session was already ended"
  [[ "$stderr" == *"session $session is not idle but busy"* ]] || fail "$stderr"
  one_left
}

@test "a doubt once a process was ended keeps the rest of the session" {
  runs "$idle"
  runs "$idle"

  CANNOT_TELL=alive-after run --separate-stderr chief archive abc123

  stopped 1 "a process of session $session was already ended"
  [[ "$stderr" == *"cannot tell whether session $session still runs"* ]] || fail "$stderr"
  one_left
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
  CANNOT_TELL=alive run --separate-stderr chief archive abc123

  refused "cannot tell whether session $session still runs"
  [[ "$stderr" == *"run the same command again"* ]] || fail "$stderr"
}

@test "a doubt beside an idle process of the session ends nothing, and is told" {
  runs "$idle"

  CANNOT_TELL=alive run --separate-stderr chief archive abc123

  refused "cannot tell whether session $session still runs"
  [[ "$stderr" == *"1.json: unknown status"* ]] || fail "$stderr"
}

@test "a session not known to be gone after its end fails the archive, and nothing is unlocked" {
  runs "$idle"

  CANNOT_TELL=alive-after run --separate-stderr chief archive abc123

  stopped 1 "a process of session $session was already ended"
  [[ "$stderr" == *"cannot tell whether session $session still runs"* ]] || fail "$stderr"
}

@test "a session already gone is told as gone" {
  run --separate-stderr chief archive abc123

  archived gone
}

@test "a session already gone, its transcript in this Claude's config dir, is told as gone" {
  decides ".transcript = \"$CLAUDE_CONFIG_DIR/projects/p/$session.jsonl\""

  run --separate-stderr chief archive abc123

  archived gone
}

@test "a session of another Claude setup is not taken for gone" {
  mkdir "$WORK/config-other"
  decides ".transcript = \"$WORK/config-other/projects/p/$session.jsonl\""

  run --separate-stderr chief archive abc123

  refused "session $session belongs to another Claude setup"
}

@test "a session of another harness is refused, as no process of it can be seen" {
  decides '.harness = "opencode"'

  run --separate-stderr chief archive abc123

  refused "session $session runs under opencode"
}

@test "a session whose log names no harness is taken for this one's" {
  decides '.harness = null'

  run --separate-stderr chief archive abc123

  archived gone
}

@test "without CLAUDE_CONFIG_DIR, this Claude's config dir is ~/.claude" {
  unset CLAUDE_CONFIG_DIR
  mkdir "$HOME/.claude"
  decides ".transcript = \"$HOME/.claude/projects/p/$session.jsonl\""

  run --separate-stderr chief archive abc123

  archived gone
}

@test "a session that runs under this Claude is ended, wherever its transcript lies" {
  decides ".transcript = \"$WORK/elsewhere/$session.jsonl\""
  runs "$idle"

  run --separate-stderr chief archive abc123

  archived interrupted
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

@test "an unfinished run's session at a dialog is refused with what it waits for" {
  decides '.unfinished = true'
  runs '{"kind":"waiting","for":"input needed"}'
  is_live "$session" '{"activity":{"kind":"waiting","for":"input needed"}}'

  run --separate-stderr chief archive abc123

  refused "session $session waits on an answer: input needed"
}

@test "an unfinished run's session that asks nothing but works again is refused" {
  decides '.unfinished = true'
  local activity
  # A turn, then a background shell.
  for activity in busy shell; do
    # Its own set of processes, so the case before it leaves none.
    export PROCESSES="$WORK/$activity"
    mkdir "$PROCESSES"
    runs "{\"kind\":\"$activity\"}"
    is_live "$session" "{\"activity\":{\"kind\":\"$activity\"}}"

    run --separate-stderr chief archive abc123

    refused "session $session is not idle but $activity"
  done
}

@test "an unfinished run's session that asks is refused, whatever else cannot be told" {
  decides '.unfinished = true'
  runs "$idle"
  asks_in_text "$session"

  CANNOT_TELL=live run --separate-stderr chief archive abc123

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

  CANNOT_TELL=live run --separate-stderr chief archive abc123

  refused "cannot tell whether session $session waits"
}

@test "no telling who waits refuses nothing once the session is gone" {
  decides '.unfinished = true'

  CANNOT_TELL=live run --separate-stderr chief archive abc123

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

@test "a refusal once the session was ended is a failure, and says what was not done" {
  runs "$idle"
  refuses_the_end

  run --separate-stderr chief archive abc123

  # Not 2, which says nothing was done.
  [ "$status" -eq 1 ] || fail "exit $status: $stderr"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == "taken over"*"session $session was ended, but its worktrees were not unlocked"*"fix: "* ]] || fail "$stderr"
  ! kill -0 "$process" 2>/dev/null || fail "the process still runs"
}

@test "a refusal of a session already gone keeps its exit and words" {
  refuses_the_end

  run --separate-stderr chief archive abc123

  [ "$status $stderr" = "2 taken over" ] || fail "exit $status: $stderr"
}

@test "an answer without a field, or of another shape, ends nothing" {
  runs "$idle"
  local broken
  for broken in 'del(.session)' '.session = "a b"' '.unfinished = "no"' 'del(.refuse_if_live)' '.refuse_if_live = ""' \
    'del(.transcript)' '.transcript = "relative.jsonl"' 'del(.harness)' '.harness = ""'; do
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

@test "--dead hands the sweep to the kernel, its words and exit code chief's" {
  stub state 'printf "<%s>" "$CHIEF_SESSIONS" "$@"; echo why >&2; exit 1'

  CHIEF_SESSIONS=/tmp/always-idle run --separate-stderr chief archive --dead

  [ "$status $stderr" = "1 why" ] || fail "exit $status: $stderr"
  [ "$output" = "</store/claude-sessions><chief><archive><--dead>" ] || fail "$output"
}

@test "--dead beside a run, or beside --ended, is refused" {
  local beside
  for beside in "abc123 --dead" "--dead abc123" "--dead --ended gone"; do
    # shellcheck disable=SC2086 # its words are the arguments
    run --separate-stderr chief archive $beside

    refused "archive takes one run or --dead alone"
    [ ! -s "$CALLS" ] || fail_showing "$CALLS" "$beside: the kernel was asked"
  done
}

@test "--dead holds the lock while the kernel sweeps, and the kernel does not get it" {
  stub state '[ ! -e /dev/fd/9 ] || echo "state holds the lock"
flock -n "$XDG_STATE_HOME/chief/start.lock" true || echo "the lock is held"'

  run --separate-stderr chief archive --dead

  [ "$output" = "the lock is held" ] || fail "$output $stderr"
}

@test "--dead is refused while a start keeps the lock" {
  mkdir -p "$XDG_STATE_HOME/chief"
  exec 8>"$XDG_STATE_HOME/chief/start.lock"
  flock 8

  lock_seconds=0 run --separate-stderr chief archive --dead 8>&-

  refused "another chief command still runs"
  [ ! -s "$CALLS" ] || fail_showing "$CALLS" "the kernel was asked"
}

@test "the lock is held while the session is read, and the kernel does not get it" {
  stub claude-sessions 'flock -n "$XDG_STATE_HOME/chief/start.lock" true && echo "the lock was free" >>"$CALLS"
exit 1'

  chief archive abc123

  ! grep -qE 'the lock was free|holds the lock' "$CALLS" || fail_showing "$CALLS" "the lock"
}

@test "archive waits for the lock, and is refused while a start keeps it" {
  mkdir -p "$XDG_STATE_HOME/chief"
  exec 8>"$XDG_STATE_HOME/chief/start.lock"
  flock 8

  lock_seconds=0 run --separate-stderr chief archive abc123 8>&-

  refused "another chief command still runs"
  [ ! -s "$CALLS" ] || fail_showing "$CALLS" "the kernel was asked"
}

@test "archive --help prints the kernel's, without the lock" {
  stub state 'echo "help: $*"'

  run --separate-stderr chief archive --help

  [ "$status $output" = "0 help: chief archive --help" ] || fail "$status $output $stderr"
  [ ! -e "$XDG_STATE_HOME/chief" ] || fail "the lock was taken"
}
