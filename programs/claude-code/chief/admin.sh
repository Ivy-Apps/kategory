# shellcheck shell=bash disable=SC2154 # set by another fragment: the assembled script is checked whole
# chief admin --order <seq> <prompt>: opens the one admin session, in the folder
# this build names, on a line of the user.
#
#   lock     the one `chief start` holds
#   decide   `state chief admin`: the kernel checks the caller, the user's line
#            and the prompt, and prints the start as one JSON object
#   guard    the build names a folder that is there, and none is open
#   trust    the folder, or fail with what the user has to trust
#   record   a note in chief's log
#   start    the session, with the id the kernel picked
#   confirm  until claude-sessions sees it
#
# chief admin --close: ends it once it is idle, and logs a note.
#
# tmux holds all there is to know of it: its name tells that one is open, its
# server's environment which session it is.

admin_tmux=chief-admin

admin() {
  case "${1-}" in
    -h | --help)
      state chief admin --help
      echo "chief admin --close ends it once it is idle"
      ;;
    --close)
      [ "$#" -eq 1 ] || refuse "admin --close takes no argument" "chief admin --close"
      close_admin
      ;;
    *) open_admin "$@" ;;
  esac
}

open_admin() {
  take_lock

  local opening session order prompt platform
  # A refusal's exit and words are the kernel's.
  opening=$(state chief admin "$@" 9>&-) || exit
  check_opening "$opening"
  session=$(jq -r .session <<<"$opening")
  order=$(jq -r .order <<<"$opening")
  prompt=$(jq -r .prompt <<<"$opening")
  platform=$(platform_of)

  [ -n "$admin_folder" ] ||
    refuse "this host names no folder for an admin session" "ask the user to set adminFolder in the host's config"
  # tmux would start it in $HOME instead.
  [ -d "$admin_folder" ] ||
    refuse "the admin folder $admin_folder is no directory here" "ask the user to make it, or to correct adminFolder in the host's config"
  [ "$platform" != darwin ] ||
    refuse "an admin session does not open on macOS" "ask the user to do this by hand"
  refuse_tmux "$admin_tmux"
  trust_or_refuse "$admin_folder" "run the same command again"

  # Before the start, so no session runs that the log does not name. The
  # arguments hold the prompt as chief gave it.
  note_admin "opening the admin session $session in $admin_folder on the user's line $order: chief admin $*"
  # start_session hands its environment to the new tmux server.
  CHIEF_ADMIN_SESSION=$session \
    start_or_fail "$admin_folder" "$admin_tmux" "$platform" admin "$prompt" "$session"
  confirm "$session" "$admin_tmux"
  printf 'chief: opened the admin session %s in %s\n' "$session" "$admin_folder"
}

close_admin() {
  take_lock
  state chief check >/dev/null 9>&- || exit 2
  # shellcheck disable=SC2310 # a predicate
  if ! tmux_runs "$admin_tmux"; then
    echo "chief: no admin session is open"
    return
  fi

  local named session how
  named=$(tmux -L "$admin_tmux" show-environment -g CHIEF_ADMIN_SESSION) ||
    refuse "cannot tell which session runs in tmux $admin_tmux" "look at it with: tmux -L $admin_tmux attach"
  session=${named#*=}
  # Sets `how`.
  end_session "$session" ""
  if [ "$how" = gone ]; then
    # One at a boot dialog never showed as running, but goes on once answered.
    refuse_tmux "$admin_tmux"
  fi
  # shellcheck disable=SC2310 # its status is the answer
  note_admin "closed the admin session $session: $how" ||
    failed "the admin session $session was closed, but that was not logged" \
      "settle what state says above, then log it with state note"
  printf 'chief: closed the admin session %s\n' "$session"
}

# check_opening <json>: the kernel's answer, every field this script reads.
check_opening() {
  jq -e '
    def text: type == "string" and length > 0;
    (.session | type == "string" and test("\\A[0-9a-f-]+\\z"))
      and (.order | text) and (.prompt | text)
  ' <<<"$1" >/dev/null ||
    failed "state chief admin printed no start this chief can read, so nothing was started" \
      "update chief and state to the same version"
}

# note_admin <text>
note_admin() {
  state note --topic admin-session --tier core "$1" >&2 9>&-
}
