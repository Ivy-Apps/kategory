# shellcheck shell=bash disable=SC2154 # set by another fragment: the assembled script is checked whole
# chief archive <run>: ends the session that leads a finished or stopped run, or
# an architect's, and unlocks the worktree chief locked for it. It removes no
# worktree, branch or run, and prints how to open the session again.
#
#   lock     the one `chief start` holds: a session still booting reads as gone
#   decide   `state chief archive`: the kernel checks the caller and all that is
#            open, and prints the session as one JSON object
#   harness  the session runs under this one, as no other's processes are seen
#   asks     the session of an unfinished run, or of an open PR, asks nothing in
#            its text
#   idle     every process of the session, read as the last step before each
#   end      SIGINT, then SIGTERM, which may leave it on the phone's list
#   record   `state chief archive --ended --session`, only once that session is
#            gone: the kernel logs the end and unlocks, unless another one leads
#            the run by then
#
# chief archive --dead: closes every run whose session is long gone, whole in
# the kernel under the same lock. There is no session to end.

archive() {
  # Alone, so that --ended, which trusts its caller, stays this script's.
  case "$#:${1-}" in
    *:-h | *:--help)
      state chief archive --help
      return
      ;;
    1:--dead)
      archive_dead
      return
      ;;
    1:*) ;;
    *) refuse "archive takes one run or --dead alone, and got $# arguments" \
      "chief archive <run>, or chief archive --dead" ;;
  esac
  take_lock

  local run=$1 decided session harness unfinished refuse_if_live transcript how told status=0
  # A refusal's exit and words are the kernel's. A process git leaves behind
  # must not keep the lock, so the kernel does not get it.
  decided=$(state chief archive "$run" 9>&-) || exit
  check_decided "$decided"
  session=$(jq -r .session <<<"$decided")
  harness=$(jq -r '.harness // empty' <<<"$decided")
  unfinished=$(jq -r .unfinished <<<"$decided")
  refuse_if_live=$(jq -r '.refuse_if_live // empty' <<<"$decided")
  transcript=$(jq -r '.transcript // empty' <<<"$decided")

  case "$harness" in
    # A log that names none may still be this one's.
    claude-code | '') ;;
    *) refuse "session $session runs under $harness, and chief sees only Claude Code's processes" \
      "ask the user to end the session by hand" ;;
  esac
  if [ "$unfinished" = true ]; then
    refuse_asking "$session"
  fi
  # Sets `how`.
  end_session "$session" "$refuse_if_live"
  if [ "$how" = gone ]; then
    refuse_foreign "$session" "$transcript"
  fi
  told=$(state chief archive "$run" --ended "$how" --session "$session" 9>&-) || status=$?
  if [ "$status" -ne 0 ]; then
    [ "$how" != gone ] || exit "$status"
    # Not the kernel's exit: its refusal says that nothing was done.
    failed "session $session was ended, but its worktrees were not unlocked" \
      "settle what state says above, then run the same command again"
  fi
  # end_process tells why.
  if [ "$how" = terminated ]; then
    told+="; the phone may still list it"
  fi
  # Claude Code finds a session only from its own folder.
  printf '%s\n' "$told; to open the session again, in its folder: claude --resume $session"
}

# archive_dead: its output and exit codes are the kernel's. Not in_kernel, whose
# exec would drop the lock or hand it to the kernel, and so to a process git
# leaves behind.
archive_dead() {
  take_lock
  CHIEF_SESSIONS=$sessions_program state chief archive --dead 9>&-
}

# check_decided <json>: the kernel's answer, every field this script reads.
check_decided() {
  jq -e '
    (.session | type == "string" and test("\\A[0-9a-f-]+\\z"))
      and (.unfinished | type == "boolean")
      and has("refuse_if_live")
      and (.refuse_if_live | . == null or (type == "string" and length > 0))
      and has("harness")
      and (.harness | . == null or (type == "string" and length > 0))
      and has("transcript")
      and (.transcript | . == null or (type == "string" and startswith("/")))
  ' <<<"$1" >/dev/null ||
    failed "state chief archive printed no answer this chief can read, so nothing was ended" \
      "update chief and state to the same version"
}

# refuse_asking <session>: refuses while the session waits on a person, a
# question in its text included, which no log holds.
refuse_asking() {
  local session=$1 told asks status=0
  told=$(claude-sessions live) || status=$?
  asks=$(jq -r --arg session "$session" \
    '.sessions[] | select(.sessionId == $session) | .activity.for // .question // empty' <<<"$told")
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
# of the session, or stops at the first read that is not all idle. Sets the
# caller's `how` to the --ended it was.
end_session() {
  local session=$1 refuse_if_live=$2 rows pid doing said='' status
  # Read anew for each process: ending the one before took seconds. From the
  # read to the signal nothing slow, as a turn may start in between.
  while true; do
    status=0
    # shellcheck disable=SC2310 # its status is the answer
    rows=$(processes_of "$session") || status=$?
    case "$status" in
      0) ;;
      1) break ;;
      *) stop "$session" "$said" "cannot tell whether session $session still runs" "run the same command again" ;;
    esac
    if [ -n "$refuse_if_live" ]; then
      stop "$session" "$said" "session $session is $refuse_if_live" "settle that, then run the same command again"
    fi
    doing=$(not_idle "$rows")
    if [ -n "$doing" ]; then
      stop "$session" "$said" "session $session is not idle but $doing" \
        "wait until its turn and its background shells are over, or answer its dialog, then run the same command again"
    fi
    pid=$(jq -rs 'first.pid' <<<"$rows")
    # shellcheck disable=SC2310 # it returns whether the process is gone
    said+=$(end_process "$pid") ||
      failed "session $session did not end" \
        "look at process $pid, and run the same command again once it is gone"
  done
  case "$said" in
    *"SIGTERM to "*) how=terminated ;;
    *"SIGINT to "*) how=interrupted ;;
    # Gone before any signal.
    *) how=gone ;;
  esac
}

# processes_of <session>: `claude-sessions alive`, its rows and exits, but 2
# also for a doubt beside a live process, which it tells on stderr alone with
# exit 0: what it cannot read may be one more process of this session.
processes_of() {
  local told status=0
  told=$(claude-sessions alive "$1" 2>&1) || status=$?
  # Each row is a JSON object on a line of its own.
  if [ "$status" -eq 0 ] && [[ $'\n'$told != *$'\n'[!\{]* ]]; then
    printf '%s\n' "$told"
    return 0
  fi
  [ -z "$told" ] || printf '%s\n' "$told" >&2
  [ "$status" -ne 0 ] || status=2
  return "$status"
}

# stop <session> <signals sent, or empty> <what> <fix>: refuses, but once a
# process was ended fails instead, as a refusal says that nothing was done.
stop() {
  if [ -z "$2" ]; then
    refuse "$3" "$4"
  fi
  failed "$3; a process of session $1 was already ended" "$4"
}

# refuse_foreign <session> <transcript, or empty>: refuses a session of another
# Claude config dir. claude-sessions reads this one's alone, so there the
# session may still run.
refuse_foreign() {
  local config=${CLAUDE_CONFIG_DIR:-$HOME/.claude} dir=$2
  [ -n "$dir" ] || return 0
  while [ -n "$dir" ]; do
    dir=${dir%/*}
    if [ "$dir" -ef "$config" ]; then
      return 0
    fi
  done
  refuse "session $1 belongs to another Claude setup and may still run: its transcript $2 is not under $config" \
    "run the same command with CLAUDE_CONFIG_DIR set to that setup's directory"
}

# not_idle <rows>: what the first row that is not idle does, or nothing.
not_idle() {
  jq -rs '
    map(.activity | select(.kind != "idle") | .kind + (if .for then " for: " + .for else "" end))
    | first // empty
  ' <<<"$1"
}

# failed <what> <fix>
failed() {
  echo "chief: $1" >&2
  echo "fix: $2" >&2
  exit 1
}
