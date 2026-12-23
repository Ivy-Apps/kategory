# shellcheck shell=bash disable=SC2154 # set by another fragment: the assembled script is checked whole
# claude-relay <run> <restart> <prompt>: starts the session that takes a run on
# after its lead's context handover, then ends the lead's own session. The
# lead runs it as `state next` says, in the run's worktree, from its Bash tool,
# so CLAUDE_PID names the predecessor: the Claude Code process it runs under.
#
#   ask     `state relay successor`: the kernel's go, logged as successor_launched,
#           the successor's session name, and its dir, where the run's lead
#           was launched
#   trust   the successor's dir, or fail with the line to resume by hand
#   start   `claude --remote-control <name> <prompt>` there, in a tmux server
#           of its own, under a systemd user scope where there is one
#   end     `state relay await bound`, then `state relay await idle`, each
#           logged and passed on a timeout; then the predecessor, then
#           `state relay ended <run>` once it is gone
#
# Two dirs: the run's worktree (pwd), where the `state` calls find the run,
# and the successor's dir, which the kernel names. Only `state relay ended`
# finds the run by its id: a Remote Control server removes the worktree it
# made for the predecessor once that exits.
#
# The successor's tmux socket and session are both claude-relay-<run>-<restart>:
# a second start of the same restart fails on the duplicate session, the
# lock on every platform. A socket of its own also gives it a tmux server
# started from this cleaned environment, not an older session's.

main() {
  case "${1-}" in
    end)
      shift
      end_predecessor "$@"
      ;;
    *) relay "$@" ;;
  esac
}

relay() {
  if [ $# -ne 3 ]; then
    echo "usage: claude-relay <run> <restart> <prompt>" >&2
    exit 2
  fi
  local run=$1 restart=$2 prompt=$3 run_dir successor_dir asked main name tmux_name platform log
  : "${CLAUDE_PID:?claude-relay: run it from the Claude Code session that hands over, which sets CLAUDE_PID}"
  run_dir=$(pwd -P)
  tmux_name="claude-relay-$run-$restart"
  platform=$(platform_of)

  # Exit 2 with what and why when the kernel refuses, as it prints them.
  asked=$(state relay successor --tmux-session "$tmux_name" --platform "$platform") || exit
  printf '%s\n' "$asked"
  name=$(sed -n 's/^session name: //p' <<<"$asked")
  : "${name:?claude-relay: state relay successor named no session}"
  successor_dir=$(sed -n 's/^successor dir: //p' <<<"$asked")
  : "${successor_dir:?claude-relay: state relay successor named no successor dir}"
  main=$(main_checkout "$successor_dir")

  # shellcheck disable=SC2310 # a predicate
  if ! trust_worktree "$successor_dir" "$main"; then
    echo "claude-relay: $successor_dir is not trusted, so a successor would wait on Claude Code's trust dialog" >&2
    echo "fix: start Claude Code once in ${main:-$successor_dir} and trust it, then end this session and resume in a fresh one with: $prompt" >&2
    exit 2
  fi

  # Only ever the dir the kernel names.
  start_session "$successor_dir" "$tmux_name" "$platform" "$name" "$prompt"
  sleep "$settle_seconds"
  if ! tmux -L "$tmux_name" has-session -t "$tmux_name" 2>/dev/null; then
    echo "claude-relay: the successor session $tmux_name exited at once" >&2
    echo "fix: end this session and resume in a fresh one with: $prompt" >&2
    exit 1
  fi
  # Run by the successor's tmux server, as this session's end ends this script.
  log=$(log_file "$tmux_name")
  tmux -L "$tmux_name" run-shell -b -c "$run_dir" \
    "$(printf '%q ' "$0" end "$run" "$CLAUDE_PID") >>$(printf '%q' "$log") 2>&1"
  echo "claude-relay: started \"$name\" (tmux -L $tmux_name attach); this session ends now"
}

# end_predecessor <run> <pid>: ends the predecessor, then logs its end in
# <run>. First it waits, up to bind_seconds, for the successor to bind the
# run, then, up to idle_seconds, for the predecessor's turn to end: a SIGINT
# mid-turn shows "task stopped" in it. A predecessor gone before a wait is
# already ended: the rest is skipped.
end_predecessor() {
  local run=$1 pid=$2
  # shellcheck disable=SC2310 # a predicate
  running "$pid" && await_end bound "$bind_seconds"
  # shellcheck disable=SC2310 # a predicate
  running "$pid" && await_end idle "$idle_seconds"
  # Under errexit: one that still runs fails the script here, its end unlogged.
  end_process "$pid"
  state relay ended "$run"
}

# await_end <bound|idle> <seconds>: `state relay await`. Any other exit than
# 0, a timeout or a `state` too old to know the command, is logged, and the
# end goes on: a stopped task beats a predecessor left running.
await_end() {
  local status=0 now
  state relay await "$1" --seconds "$2" || status=$?
  if [ "$status" -ne 0 ]; then
    now=$(date -u +%FT%TZ)
    echo "$now claude-relay: state relay await $1 exited $status, so the end goes on"
  fi
}

log_file() {
  local dir="${XDG_STATE_HOME:-$HOME/.local/state}/claude-relay"
  mkdir -p "$dir"
  printf '%s\n' "$dir/$1.log"
}
