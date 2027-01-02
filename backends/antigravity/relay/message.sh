# shellcheck shell=bash
# tell_lead: a message to a conversation of an agy that runs, from outside it. A
# fragment for the scripts that wake a lead or answer it.

# tell_lead <launch> <conversation> <text>: starts a turn of the idle
# conversation, or adds the text to the turn at work. A draft of the user stays
# unsent. 1 when it was not sent: agy has ended, no agent ran a shell command in
# this launch, or the conversation is not this agy's. That one is checked here,
# as agy takes it too and runs a turn nobody sees.
tell_lead() {
  local launch=$1 conversation=$2 text=$3
  local store=${XDG_STATE_HOME:?}/kategory-antigravity holder
  { holder=$(<"$store/launches/$conversation"); } 2>/dev/null || return 1
  [[ $holder == "$launch" ]] || return 1
  # The token stays in this subshell and out of agy's arguments, which any user
  # of the machine can list.
  (
    unset "${!ANTIGRAVITY_@}"
    # shellcheck source=/dev/null # ../hooks/env.sh writes it
    . "$store/addresses/$launch" || exit
    export ANTIGRAVITY_LS_ADDRESS ANTIGRAVITY_CSRF_TOKEN
    # Its answer, or why it failed, is for the caller's log.
    exec agy agentapi send-message "$conversation" "$text" >&2
  ) || return 1
}
