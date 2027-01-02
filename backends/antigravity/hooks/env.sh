# shellcheck shell=bash
# BASH_ENV of agy: bash sources it before each shell command of an agent. It
# refuses the command with 97 unless a hook of this launch has answered in this
# conversation, so an agent whose hooks never loaded runs nothing. The first
# command of a launch also saves agy's local address, for ../relay/message.sh.
#
# It runs inside the agent's command: it prints nothing on success, sets no
# shell option and keeps its variables in a subshell.

# Not an agent's command: agy's own start script is bash too. BASH_ENV stays,
# for the commands to come.
if [ -z "${ANTIGRAVITY_CONVERSATION_ID-}" ]; then return 0; fi

(
  refuse() {
    echo "kategory: command not run, $1. Tell the user to restart agy with its launcher." >&2
    exit 97
  }

  # The address and token hold for as long as agy runs, and only an agent's shell
  # has them. So once per launch is enough, and the supervisor removes the file.
  # ../relay/relay.sh does too once a relay failed, and the next command saves it.
  # Not in $XDG_RUNTIME_DIR: macOS has none, and secret-paths.nix needs one fixed
  # path. Without the file a stopped lead is not woken, which is no reason to
  # refuse a command.
  save_address() {
    local folder=$state_home/kategory-antigravity/addresses
    local file=$folder/$KATEGORY_LAUNCH_ID new
    if [[ -z ${ANTIGRAVITY_LS_ADDRESS-} || -z ${ANTIGRAVITY_CSRF_TOKEN-} || -e $file ]]; then return 0; fi
    # A program below that is a bash script would save too, without end.
    unset BASH_ENV
    umask 077
    mkdir -p "$folder" && new=$(mktemp "$folder/new.XXXXXXXXXX") || return 0
    {
      printf 'ANTIGRAVITY_LS_ADDRESS=%q\nANTIGRAVITY_CSRF_TOKEN=%q\n' \
        "$ANTIGRAVITY_LS_ADDRESS" "$ANTIGRAVITY_CSRF_TOKEN" >"$new" && mv -f "$new" "$file"
    } || rm -f "$new"
  }

  # RFC 9562, lower case as the hooks write it. In C, a-f is six letters.
  LC_ALL=C
  uuid='^[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}$'

  # Checked before it names a file.
  [[ $ANTIGRAVITY_CONVERSATION_ID =~ $uuid ]] || refuse "the conversation id is not a UUID"
  [[ ${ANTIGRAVITY_ROOT_CONVERSATION_ID-} =~ $uuid ]] || refuse "the root conversation id is not a UUID"
  [[ ${KATEGORY_LAUNCH_ID-} =~ $uuid ]] || refuse "KATEGORY_LAUNCH_ID is not a UUID"

  # The rule of agent_hook.py's state_home: a relative path counts as unset.
  case ${XDG_STATE_HOME-} in
    /*) state_home=$XDG_STATE_HOME ;;
    *) state_home=${HOME-}/.local/state ;;
  esac
  [[ $state_home == /* ]] || refuse "neither XDG_STATE_HOME nor HOME is an absolute path"

  launch_file=$state_home/kategory-antigravity/launches/$ANTIGRAVITY_CONVERSATION_ID
  { launch=$(<"$launch_file"); } 2>/dev/null || refuse "no hook has answered in this conversation"
  [[ $launch == "$KATEGORY_LAUNCH_ID" ]] || refuse "no hook has answered since agy was launched"

  save_address 2>/dev/null || :
) || exit 97

export STATE_SESSION=$ANTIGRAVITY_ROOT_CONVERSATION_ID
# A nested bash keeps the STATE_SESSION it is given.
unset BASH_ENV
