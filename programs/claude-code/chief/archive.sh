# shellcheck shell=bash disable=SC2154 # set by another fragment: the assembled script is checked whole
# chief archive <run>: ends the session that leads a finished run, or an
# architect's, and unlocks the worktree chief locked for it. It removes no
# worktree, branch or run.
#
#   lock     the one `chief start` holds: a session still booting reads as gone
#   decide   `state chief archive`: the kernel checks the caller and all that is
#            open, and prints the session as one JSON object
#   asks     an unfinished run's session asks nothing in its text
#   idle     every process of the session, read as the last step before each
#   end      SIGINT, then SIGTERM
#   record   `state chief archive --ended --session`, only once that session is
#            gone: the kernel logs the end and unlocks, unless another one leads
#            the run by then

archive() {
  # Alone, so that --ended, which trusts its caller, stays this script's.
  case "$#:${1-}" in
    *:-h | *:--help)
      state chief archive --help
      return
      ;;
    1:*) ;;
    *) refuse "archive takes one run, and got $# arguments" "chief archive <run>" ;;
  esac
  take_lock

  local run=$1 decided session unfinished refuse_if_live how
  # A refusal's exit and words are the kernel's. A process git leaves behind
  # must not keep the lock, so the kernel does not get it.
  decided=$(state chief archive "$run" 9>&-) || exit
  check_decided "$decided"
  session=$(jq -r .session <<<"$decided")
  unfinished=$(jq -r .unfinished <<<"$decided")
  refuse_if_live=$(jq -r '.refuse_if_live // empty' <<<"$decided")

  if [ "$unfinished" = true ]; then
    refuse_asking "$session"
  fi
  # Sets `how`.
  end_session "$session" "$refuse_if_live"
  state chief archive "$run" --ended "$how" --session "$session" 9>&-
}

# check_decided <json>: the kernel's answer, every field this script reads.
check_decided() {
  jq -e '
    (.session | type == "string" and test("\\A[0-9a-f-]+\\z"))
      and (.unfinished | type == "boolean")
      and has("refuse_if_live")
      and (.refuse_if_live | . == null or (type == "string" and length > 0))
  ' <<<"$1" >/dev/null || {
    echo "chief: state chief archive printed no answer this chief can read, so nothing was ended" >&2
    echo "fix: update chief and state to the same version" >&2
    exit 1
  }
}

# refuse_asking <session>: refuses while the session waits on a person, a
# question in its text included, which no log holds.
refuse_asking() {
  local session=$1 rows asks status=0
  rows=$(claude-sessions waits) || status=$?
  asks=$(jq -r --arg session "$session" \
    'select(.sessionId == $session) | .wait | .line // .for' <<<"$rows")
  if [ -n "$asks" ]; then
    refuse "session $session waits on an answer: $asks" \
      "settle it in that session, then run the same command again"
  fi
  [ "$status" -ne 0 ] || return 0
  # The doubt may be about this session, unless it is gone.
  status=0
  claude-sessions alive "$session" >/dev/null || status=$?
  [ "$status" -eq 1 ] ||
    refuse "cannot tell whether session $session waits on an answer" "run the same command again"
}

# end_session <session> <why not while it lives, or empty>: ends each process
# of the session, or refuses, with none signalled unless one took up work while
# another was ending. Sets the caller's `how` to the --ended it was.
end_session() {
  local session=$1 refuse_if_live=$2 rows pids pid first said='' status=0
  # From this read to the signals nothing slow: a turn may start in between.
  rows=$(claude-sessions alive "$session") || status=$?
  case "$status" in
    0) ;;
    1)
      how=gone
      return
      ;;
    *) refuse "cannot tell whether session $session still runs" "run the same command again" ;;
  esac
  if [ -n "$refuse_if_live" ]; then
    refuse "session $session is $refuse_if_live" "settle that, then run the same command again"
  fi
  refuse_not_idle "$session" "$rows"
  pids=$(jq -r .pid <<<"$rows")
  first=${pids%%$'\n'*}
  for pid in $pids; do
    # Ending the one before took seconds, so what was read is old.
    if [ "$pid" != "$first" ]; then
      status=0
      rows=$(claude-sessions alive "$session") || status=$?
      case "$status" in
        0) refuse_not_idle "$session" "$rows" ;;
        1) break ;;
        *) refuse "cannot tell whether the rest of session $session is idle" "run the same command again" ;;
      esac
    fi
    # shellcheck disable=SC2310 # it returns whether the process is gone
    said+=$(end_process "$pid") || {
      echo "chief: session $session did not end, so nothing was unlocked" >&2
      echo "fix: look at process $pid, and run the same command again once it is gone" >&2
      exit 1
    }
  done
  status=0
  claude-sessions alive "$session" >/dev/null || status=$?
  if [ "$status" -ne 1 ]; then
    echo "chief: session $session was ended, but is not known to be gone, so nothing was unlocked" >&2
    echo "fix: run the same command again" >&2
    exit 1
  fi
  case "$said" in
    *"SIGTERM to "*) how=terminated ;;
    *"SIGINT to "*) how=interrupted ;;
    # Each exited by itself after the read.
    *) how=gone ;;
  esac
}

# refuse_not_idle <session> <rows>: refuses while a process of it is not idle.
refuse_not_idle() {
  local doing
  doing=$(not_idle "$2")
  if [ -n "$doing" ]; then
    refuse "session $1 is not idle but $doing" \
      "wait until its turn and its background shells are over, or answer its dialog, then run the same command again"
  fi
}

# not_idle <rows>: what the first row that is not idle does, or nothing.
not_idle() {
  jq -rs '
    map(.activity | select(.kind != "idle") | .kind + (if .for then " for: " + .for else "" end))
    | first // empty
  ' <<<"$1"
}
