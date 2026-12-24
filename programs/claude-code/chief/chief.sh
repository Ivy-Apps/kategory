# shellcheck shell=bash disable=SC2154 # set by another fragment: the assembled script is checked whole
# chief watch [<digest>]: prints what waits on the user or on chief, once it is
# not the snapshot of that digest.
# chief merge <pr url> [--judged <head> "<why>"]: merges a PR the watch prints
# as approved.
#
# Both are the kernel's: its output, words and exit codes are chief's.

main() {
  case "${1-}" in
    watch) in_kernel "$@" ;;
    merge) in_kernel "$@" ;;
    *)
      usage >&2
      exit 2
      ;;
  esac
}

usage() {
  echo "usage: chief watch [<digest>]"
  echo "       chief merge <pr url> [--judged <head> \"<why>\"]"
}

# in_kernel <verb> <args>: `state` knows no harness, so it is told which program
# answers for a session. Always this one, whatever the caller's environment says.
in_kernel() {
  CHIEF_SESSIONS=$sessions_program exec state chief "$@"
}
