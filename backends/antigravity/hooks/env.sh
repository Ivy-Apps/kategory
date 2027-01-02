# shellcheck shell=bash
# BASH_ENV of agy: bash sources it before each shell command of an agent. It
# refuses the command with 97 unless a hook of this launch has answered in this
# conversation, so an agent whose hooks never loaded runs nothing.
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
) || exit 97

export STATE_SESSION=$ANTIGRAVITY_ROOT_CONVERSATION_ID
# A nested bash keeps the STATE_SESSION it is given.
unset BASH_ENV
