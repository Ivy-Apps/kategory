# shellcheck shell=bash disable=SC2154 # set by wake.nix's toShellVars: the assembled script is checked whole
# antigravity-wake <launch> <conversation>: wakes a lead that stopped too early.
# ../hooks/agy_hook.py starts it detached, in the lead's folder, each time the
# lead's turn ends. From backends/claude-code/wake/claude-wake.sh. That one is a
# hook whose exit wakes Claude. agy has no such hook, so this one sends a message.
#
#   arm     `state wake arm`: with no live run it ends at once
#   sleep   $sleep_seconds, past the kernel's stall threshold
#   check   `state wake check`: on exit 2 the lead gets its stderr. It also
#           restarts the kernel's clock, so of two sleepers only one wakes it
#
# KATEGORY_WAKE=off, that exact value only, ends it at once. Nobody reads what it
# prints: a wake that fails is a lead that sleeps on.

main() {
  local launch=$1 conversation=$2 reminder status=0
  [[ ${KATEGORY_WAKE-} != off ]] || return 0
  export STATE_SESSION=$conversation

  "$state" wake arm >/dev/null 2>&1 || return 0
  sleep "$sleep_seconds"
  # The supervisor removed it: agy has ended. A check now would spend the wake.
  [[ -e ${XDG_STATE_HOME:?}/kategory-antigravity/addresses/$launch ]] || return 0
  reminder=$("$state" wake check 2>&1 >/dev/null) || status=$?
  [[ $status -eq 2 ]] || return 0
  tell_lead "$launch" "$conversation" "$reminder"
}
