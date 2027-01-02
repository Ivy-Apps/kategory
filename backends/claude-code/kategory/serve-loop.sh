# shellcheck shell=bash
# claude-kategory-rc-loop <seconds> <command> [argument...]: runs a server and
# starts it again, <seconds> later, each time it stops by itself.
#
#   0                   it was asked to stop: the loop ends with 0
#   129, 130, 143       the same, by HUP, INT or TERM
#   1 on a first run shorter than <seconds>
#                       a person has to act, such as log in: the loop ends with 1
#   any other 1         it worked before, so it is as likely the network: again
#   anything else       again: 4 is Claude Code's "stopped by itself", 69 its
#                       "could not register", the rest a crash
#
# The server stays in the foreground, so it keeps the terminal. Bash runs a
# trap only once the foreground command ended, so a signal goes to the process
# group, as Ctrl-C's does: then the server or the wait ends at once too.
#
# `sleep` comes from the PATH the server gets, which a PATH of this program's
# own would change.

serve_loop() {
  local seconds=$1 first=1 code started
  shift
  trap 'exit 0' HUP INT TERM
  while true; do
    code=0
    started=$SECONDS
    "$@" || code=$?
    case $code in
      0 | 129 | 130 | 143) exit 0 ;;
      1) [ "$first" = 0 ] || [ "$((SECONDS - started))" -ge "$seconds" ] || exit 1 ;;
      *) ;;
    esac
    first=0
    echo "claude-kategory-rc: the server stopped with exit code $code. It starts again in $seconds seconds. Ctrl-C ends it." >&2
    # Ended by a signal to the group, it must not end the loop before the trap.
    sleep "$seconds" || true
  done
}

serve_loop "$@"
