# shellcheck shell=bash
# tell_lead: a message to a conversation of an agy that runs, from outside it, and
# address_file, which it needs. A fragment for the scripts that wake a lead or
# answer it.

# tell_lead <launch> <conversation> <text>: starts a turn of the idle
# conversation, or adds the text to the turn at work. A draft of the user stays
# unsent. 1 when it was not sent: agy has ended, no agent ran a shell command in
# this launch or since its failed relay, or the conversation is not this agy's.
# That one is checked here, as agy takes it too and runs a turn nobody sees.
tell_lead() {
  local launch=$1 conversation=$2 text=$3
  local holder address
  { holder=$(<"${XDG_STATE_HOME:?}/kategory-antigravity/launches/$conversation"); } 2>/dev/null || return 1
  [[ $holder == "$launch" ]] || return 1
  address=$(address_file "$launch")
  # The token stays in this subshell and out of agy's arguments, which any user
  # of the machine can list.
  (
    unset "${!ANTIGRAVITY_@}"
    # shellcheck source=/dev/null # ../hooks/env.sh writes it
    . "$address" || exit
    export ANTIGRAVITY_LS_ADDRESS ANTIGRAVITY_CSRF_TOKEN
    # Its answer, or why it failed, is for the caller's log.
    exec agy agentapi send-message "$conversation" "$text" >&2
  ) || return 1
}

# address_file <launch>: where ../hooks/env.sh saves the address of that agy.
address_file() {
  printf '%s\n' "${XDG_STATE_HOME:?}/kategory-antigravity/addresses/$1"
}
