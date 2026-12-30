# shellcheck shell=bash
# Runs the hook translator for one agy event and lets out only a whole answer:
#
#   hook-wrapper <limit> <grace> <max bytes> <translator> <config.json> <role> <event>
#
# The translator gets one more argument, a file for the names of the notes in its
# answer, each ended by a NUL. They are removed here, once the answer is out: a
# failure before that gives a note twice, never not at all.
#
# agy runs the tool on anything but one exact deny: a crash, a hang, a cut-off
# or an empty answer. So a PreToolUse without a clear allow or deny prints
# nothing and exits 1, and the deny behind `||` in the hook line speaks. Any
# other event prints nothing and exits 0, which agy takes as no answer.
#
# bash reads BASH_ENV before line 1, and env.sh ends a shell no hook has
# answered for yet. So the hook line itself, which `sh` runs, unsets it first.
# Here it is for what the translator starts. An inherited STATE_SESSION would
# have `state` refuse the hook's own calls.
unset BASH_ENV STATE_SESSION
set -euo pipefail

limit=$1 grace=$2 max_bytes=$3
shift 3
event=$4

scratch=
finish() {
  local status=$?
  if [ -n "$scratch" ]; then
    cat "$scratch/stderr" >&2 || true
    # A failure here would put the hook line's deny behind a printed answer.
    rm -rf "$scratch" || true
  fi
  if [ "$status" -ne 0 ]; then
    echo "hook-wrapper: no answer to $event, status $status" >&2
    case $event in
      PreToolUse) exit 1 ;;
      *) exit 0 ;;
    esac
  fi
}
trap finish EXIT

# Past agy's cap the whole answer is lost.
under_cap() {
  local bytes
  bytes=$(wc -c <"$1")
  [ "$bytes" -lt "$max_bytes" ]
}

scratch=$(mktemp -d)
: >"$scratch/stderr"
: >"$scratch/sent"

# Files, not pipes: a process the translator leaves behind would hold a pipe
# open, and agy would wait on it past its own limit.
timeout -k "$grace" "$limit" "$@" "$scratch/sent" >"$scratch/answer" 2>"$scratch/stderr"
under_cap "$scratch/answer"

case $event in
  PreToolUse)
    jq -ces '
      select(length == 1) | .[0]
      | select(type == "object")
      | select(.decision == "allow" or .decision == "deny")
    ' "$scratch/answer" >"$scratch/verdict"
    # Again: jq writes some characters longer than it read them.
    under_cap "$scratch/verdict"
    cat "$scratch/verdict"
    ;;
  *)
    cat "$scratch/answer"
    mapfile -d '' -t sent <"$scratch/sent"
    # The answer is out: a note that stays is only given again.
    rm -f -- "${sent[@]}" || true
    ;;
esac
