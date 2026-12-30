#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs, and a masked failure fails the assertion around it
# chief admin, assembled as default.nix splices it. Doubles for what is outside
# it: `state` answers `chief admin` with $OPENING, tmux keeps the session's
# environment in $TMUX_SESSION, a file that is there while it is open, and
# claude-sessions prints $ACTIVITY for the process $PID while that runs. The
# first two record their calls.

load ../../../tools/shell-check/test_helper

session=11111111-aaaa-4aaa-8aaa-111111111111

setup() {
  export WORK="$BATS_TEST_TMPDIR"
  export HOME="$WORK/home" XDG_STATE_HOME="$WORK/state-home" CALLS="$WORK/calls"
  export OPENING="$WORK/opening.json" TMUX_SESSION="$WORK/tmux-session" PID="$WORK/pid"
  export ACTIVITY=idle
  unset CLAUDE_CONFIG_DIR CLAUDE_RELAY_PERMISSION_MODE CHIEF_ADMIN_SESSION
  mkdir -p "$HOME" "$WORK/admin folder"
  : >"$CALLS"
  folder="$WORK/admin folder"
  jq -n --arg dir "$folder" '{projects: {($dir): {hasTrustDialogAccepted: true}}}' >"$HOME/.claude.json"
  opens .

  stub state 'echo "state $*" >>"$CALLS"
[ ! -e /dev/fd/9 ] || echo "state holds the lock" >>"$CALLS"
case "$1 ${2-}" in
  "chief admin") cat "$OPENING" ;;
  "chief check") echo abc123; exit "${CHECK_EXIT:-0}" ;;
  note*) echo "logged: noted"; exit "${NOTE_EXIT:-0}" ;;
esac'
  stub tmux 'open() { [ -e "$TMUX_SESSION" ] && { [ ! -e "$PID" ] || kill -0 "$(cat "$PID")" 2>/dev/null; }; }
case "$3" in
  has-session) open ;;
  show-environment) grep "^$5=" "$TMUX_SESSION" ;;
  new-session)
    echo "tmux $*" >>"$CALLS"
    env >"$TMUX_SESSION" ;;
esac'
  # A session just started has no process here, but shows as running.
  stub claude-sessions '[ "${UNSEEN-}" != yes ] || exit 1
[ -e "$PID" ] || exit 0
kill -0 "$(cat "$PID")" 2>/dev/null || exit 1
jq -nc --argjson pid "$(cat "$PID")" "{pid: \$pid, activity: {kind: env.ACTIVITY}}"'
  stub systemctl 'exit 1'
  stub uname 'echo "${OS_NAME:-Linux}"'
}

teardown() {
  stop_background
}

# opens <jq filter>: what the kernel answers, a start changed by the filter.
opens() {
  jq -n --arg session "$session" \
    '{session: $session, order: "abc123:7", prompt: "/deploy x \n\nthe words;\nEnd."} | '"$1" >"$OPENING"
}

# is_open: an admin session runs.
is_open() {
  echo "CHIEF_ADMIN_SESSION=$session" >"$TMUX_SESSION"
  has_process
}

# has_process: the open session has a process, in the background.
has_process() {
  in_background sleep 600
  echo "$!" >"$PID"
}

# lock_is_held: another chief command keeps the lock, on fd 8.
lock_is_held() {
  mkdir -p "$XDG_STATE_HOME/chief"
  exec 8>"$XDG_STATE_HOME/chief/start.lock"
  flock 8
}

# The assembled script, its settings as default.nix's toShellVars writes them.
chief() {
  {
    echo "claude=(claude --flavor-flag) end_seconds=1 lock_seconds=${lock_seconds:-5} confirm_seconds=5"
    echo "admin_folder='${admin_folder-$folder}'"
    echo "source '$BATS_TEST_DIRNAME/../relay/trust.sh'"
    echo "source '$BATS_TEST_DIRNAME/../relay/session.sh'"
    echo "source '$BATS_TEST_DIRNAME/archive.sh'"
    echo "source '$BATS_TEST_DIRNAME/admin.sh'"
    echo "source '$BATS_TEST_DIRNAME/chief.sh'"
    echo 'main "$@"'
  } >"$WORK/chief"
  timeout 30 bash -euo pipefail "$WORK/chief" "$@"
}

# stopped <exit> <words>: that exit, with the words and a fix, and nothing
# logged or started.
stopped() {
  [ "$status" -eq "$1" ] || fail "exit $status: $output $stderr"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == *"$2"*"fix: "* ]] || fail "no reason or no fix: $stderr"
  ! grep -qE '^(state note|tmux)' "$CALLS" || fail_showing "$CALLS" "it went on"
}

@test "an admin session is logged, then starts in its folder with the kernel's id and prompt" {
  run --separate-stderr chief admin --order 7 "/deploy  x"

  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
  [ "$output" = "chief: opened the admin session $session in $folder" ] || fail "$output"
  diff - "$CALLS" <<END || fail "not these calls in this order"
state chief admin --order 7 /deploy  x
state note --topic admin-session --tier core opening the admin session $session in $folder on the user's line abc123:7: chief admin --order 7 /deploy  x
tmux -L chief-admin new-session -d -s chief-admin -c $folder -x 200 -y 50 env -u TMUX -u TMUX_PANE claude --flavor-flag --session-id $session --name admin --remote-control admin /deploy x 

the words;
End.
END
}

@test "the kernel's refusal ends the open with its exit and words" {
  stub state 'echo "not in force" >&2; exit 2'

  run --separate-stderr chief admin --order 7 "/deploy x"

  [ "$status$output $stderr" = "2 not in force" ] || fail "$status $output $stderr"
  [ ! -s "$CALLS" ] || fail_showing "$CALLS" "it went on"
}

@test "an answer without a field starts nothing" {
  local broken
  for broken in 'del(.session)' '.session = "a b"' '.order = null' '.prompt = ""'; do
    opens "$broken"
    run --separate-stderr chief admin --order 7 "/deploy x"
    stopped 1 "no start this chief can read"
  done
}

@test "a host that names no folder is refused" {
  admin_folder='' run --separate-stderr chief admin --order 7 "/deploy x"

  stopped 2 "names no folder"
}

@test "a folder that is not there is refused, and named" {
  rmdir "$folder"

  run --separate-stderr chief admin --order 7 "/deploy x"

  stopped 2 "$folder is no directory"
}

@test "macOS is refused" {
  OS_NAME=Darwin run --separate-stderr chief admin --order 7 "/deploy x"

  stopped 2 "macOS"
}

@test "a second one is refused while the first is open" {
  is_open

  run --separate-stderr chief admin --order 7 "/deploy x"

  stopped 2 "still open in tmux: chief-admin"
}

@test "an untrusted folder is refused, and named to trust" {
  echo '{}' >"$HOME/.claude.json"

  run --separate-stderr chief admin --order 7 "/deploy x"

  stopped 2 "$folder is not trusted"
  [[ "$stderr" == *"start Claude Code once in $folder and trust it"* ]] || fail "$stderr"
}

@test "an open that is not logged starts nothing" {
  NOTE_EXIT=2 run --separate-stderr chief admin --order 7 "/deploy x"

  [ "$status$output" = 2 ] || fail "$status $output $stderr"
  ! grep -q '^tmux' "$CALLS" || fail_showing "$CALLS" "a session started"
}

@test "the session an open started is the one a close ends, and the close is logged" {
  chief admin --order 7 "/deploy x"
  has_process
  : >"$CALLS"

  run --separate-stderr chief admin --close

  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
  [ "$output" = "chief: closed the admin session $session" ] || fail "$output"
  ! kill -0 "$(cat "$PID")" 2>/dev/null || fail "the process still runs"
  # A background process ignores SIGINT.
  diff - "$CALLS" <<END || fail "not these calls in this order"
state chief check
state note --topic admin-session --tier core closed the admin session $session: terminated
END
}

@test "a close with none open succeeds, and logs nothing" {
  run --separate-stderr chief admin --close

  [ "$status $output" = "0 chief: no admin session is open" ] || fail "$status $output $stderr"
  ! grep -q '^state note' "$CALLS" || fail_showing "$CALLS" "it was logged"
}

@test "a busy one is not closed" {
  is_open

  ACTIVITY=busy run --separate-stderr chief admin --close

  stopped 2 "session $session is not idle but busy"
  kill -0 "$(cat "$PID")" || fail "its process was ended"
}

@test "one that never showed as running is not closed while its tmux session is open" {
  is_open

  UNSEEN=yes run --separate-stderr chief admin --close

  stopped 2 "still open in tmux: chief-admin"
}

@test "a tmux session that names no session is not closed" {
  is_open
  : >"$TMUX_SESSION"

  run --separate-stderr chief admin --close

  stopped 2 "cannot tell which session"
}

@test "a caller that is not chief closes nothing" {
  is_open

  CHECK_EXIT=1 run --separate-stderr chief admin --close

  [ "$status$output" = 2 ] || fail "$status $output $stderr"
  kill -0 "$(cat "$PID")" || fail "its process was ended"
}

@test "a close that is not logged fails, and says the session is closed" {
  is_open

  NOTE_EXIT=1 run --separate-stderr chief admin --close

  [ "$status$output" = 1 ] || fail "$status $output $stderr"
  [[ "$stderr" == *"$session was closed, but that was not logged"*"fix: "* ]] || fail "$stderr"
}

@test "an open is refused while another chief command keeps the lock" {
  lock_is_held

  lock_seconds=0 run --separate-stderr chief admin --order 7 "/deploy x" 8>&-

  stopped 2 "another chief command still runs"
  [ ! -s "$CALLS" ] || fail_showing "$CALLS" "the kernel was asked"
}

@test "a close is refused while another chief command keeps the lock" {
  lock_is_held

  lock_seconds=0 run --separate-stderr chief admin --close 8>&-

  stopped 2 "another chief command still runs"
  [ ! -s "$CALLS" ] || fail_showing "$CALLS" "the kernel was asked"
}

@test "--close with an argument is refused" {
  run --separate-stderr chief admin --close now

  stopped 2 "takes no argument"
}

@test "--help prints the kernel's flags and --close, without the lock" {
  stub state 'echo "help: $*"'

  run --separate-stderr chief admin --help

  [[ "$status $output" == "0 help: chief admin --help"*"--close"* ]] || fail "$status $output $stderr"
  [ ! -e "$XDG_STATE_HOME/chief" ] || fail "the lock was taken"
}
