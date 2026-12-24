# shellcheck shell=bash disable=SC2154 # set by another fragment: the assembled script is checked whole
# chief archive <run>: ends the session of an agent that finished, and unlocks
# its worktree (archive.sh).
# chief close-issue <flags>: closes one GitHub issue, whole in the kernel.
#
# stdout of these two holds one line, what was done. Exit 0 done, 2 refused
# with nothing done, 1 failed.
#
# chief watch [<digest>]: prints what waits on the user or on chief, once it is
# not the snapshot of that digest.
# chief merge <pr url> [--judged <head> "<why>"]: merges a PR the watch prints
# as approved.
#
# These two are the kernel's: its output, words and exit codes are chief's.

main() {
  case "${1-}" in
    archive)
      shift
      archive "$@"
      ;;
    close-issue)
      shift
      close_issue "$@"
      ;;
    watch) in_kernel "$@" ;;
    merge) in_kernel "$@" ;;
    -h | --help) usage ;;
    *)
      usage >&2
      exit 2
      ;;
  esac
}

usage() {
  echo "usage: chief archive <run>"
  echo "       chief close-issue ... (chief close-issue --help lists its flags)"
  echo "       chief watch [<digest>]"
  echo "       chief merge <pr url> [--judged <head> \"<why>\"]"
}

# in_kernel <verb> <args>: `state` knows no harness, so it is told which program
# answers for a session. Always this one, whatever the caller's environment says.
in_kernel() {
  CHIEF_SESSIONS=$sessions_program exec state chief "$@"
}

close_issue() {
  # The kernel parses the flags, so its help is the only list of them.
  case "${1-}" in
    -h | --help)
      state chief close-issue --help
      return
      ;;
    *) ;;
  esac
  take_lock
  state chief close-issue "$@" 9>&-
}

# Holds fd 9 on the lock file until this script ends. A child that outlives it
# would keep the lock, so each one that may is started with 9>&-. Not {fd}: a
# redirection of a named one outlives its command and would drop the lock here.
take_lock() {
  local dir="${XDG_STATE_HOME:-$HOME/.local/state}/chief"
  mkdir -p "$dir"
  exec 9>"$dir/start.lock"
  flock -w "$lock_seconds" 9 ||
    refuse "another chief start still runs after $lock_seconds s" "run this one again once it is done"
}

# refuse <what> <fix>
refuse() {
  echo "chief: $1" >&2
  echo "fix: $2" >&2
  exit 2
}
