# shellcheck shell=bash disable=SC2154 # set by default.nix: the assembled script is checked whole
# Starts agy with our config, lead and hooks, its files in ~/$kategory_dir.
#
#   <name> [agy's options]                    a session. A first message: -i "<text>"
#   <name> login | logout | usage | models    agy's own command on the same login
#
# Exit codes: 2 for a call it does not take, 1 when the project or the machine is
# in the way, else supervise.py's.
#
# In ~/$kategory_dir, which only the user may read:
#   Owned: $build_id/build, the config and its GC root; $build_id/config and
#     $build_id/antigravity-cli, links to that config and to state/. A folder per
#     build, as a conversation keeps its build's paths: with these collected agy
#     resumes it without hooks, and says nothing.
#   Keyed: state/cache/onboarding.json, `onboardingComplete`: no first-run screens.
#   Untouched: the rest of state/, agy's own files with the login, and xdg-state/,
#     the run store and the hooks' files. Among those is the addresses folder,
#     kategory-antigravity/addresses/: hooks/env.sh saves agy's local address and
#     token there, and the supervisor removes them when agy ends, or
#     ../relay/relay.sh when a relay failed. The supervisor also names the log of
#     each run in state/log/, agy writes it. And antigravity-relay/, a log for
#     each handover, which ../relay/relay.sh writes.
# Two starts at once can lose a key agy wrote in onboarding.json at that moment.
#
# KATEGORY_LEAD_MODEL is the model of the lead, and so of its agents. The user's
# --model wins over it. With either, the effort is agy's default for that model.

refuse() {
  echo "$kategory_dir: $1" >&2
  exit "$2"
}

# ---- What can be refused. Nothing is written before all of it has passed ------

[[ ${HOME-} == /* ]] || refuse "HOME is not an absolute path." 2
chosen_model=${KATEGORY_LEAD_MODEL-}
[[ $chosen_model != */* ]] || refuse "KATEGORY_LEAD_MODEL=$chosen_model is not a Gemini model's id, such as gemini-4-neon." 2

root=$HOME/$kategory_dir
state=$root/state
gemini=$root/$build_id
# agy trusts the folder by its real path.
cd -P . || exit

case ${1--} in
  -*)
    command=session
    # -E: no PYTHONPATH of the caller.
    agent=$("$python" -E "$programs/agent_names.py" --lead "$lead" --state "$state" -- "$@") || exit
    ;;
  login | logout | usage | models)
    command=$1
    ;;
  *)
    refuse "\"$1\" is not a command it takes: login, logout, usage or models. For a first message, use -i \"<text>\"." 2
    ;;
esac

# ---- ~/$kategory_dir ----------------------------------------------------------

# By a rename, so agy never finds one missing.
link() {
  ln -sfn "$1" "$2.$$"
  mv -T "$2.$$" "$2"
}

# In a subshell: agy keeps the caller's umask.
(
  umask 077
  mkdir -p "$state" "$root/xdg-state" "$gemini"
)
chmod 700 "$root"
# Its output is the path, which would end up in a headless answer.
"$nix_store" --realise "$config" --add-root "$gemini/build" >/dev/null ||
  refuse "could not keep $config from Nix's garbage collection, so agy is not started." 1
link build/config "$gemini/config"
link ../state "$gemini/antigravity-cli"
# shellcheck disable=SC2016 # jq's variable
"$keyed_json_update" "$state/cache/onboarding.json" '. + $nix[0]' "$onboarding"

# ---- agy ----------------------------------------------------------------------

# Another agent's session may be around this one. These would name its relay, its
# launcher, its tools or its conversation as ours, or pick another account.
unset AGENT_RELAY KATEGORY_LAUNCHER KATEGORY_LAUNCHER_PID \
  STATE_CONTINUER STATE_SPAWNER STATE_SESSION AGY_ADC_AUTH "${!ANTIGRAVITY_@}"
# Bash reads no BASH_ENV in posix mode, nor when it is privileged. These would
# start every shell of an agent so. SHELLOPTS cannot be unset, as it is readonly.
unset POSIXLY_CORRECT
export -n SHELLOPTS

[[ $command == session ]] || exec agy --gemini_dir "$gemini" "$@"

# The phone can join only with a Google login, which agy has to ask Google about.
# With an API key it exits on the flag.
remote=()
if [[ $interactive == true && -z ${GEMINI_API_KEY-} ]] &&
  timeout -k 2 10 agy --gemini_dir "$gemini" login --status </dev/null >/dev/null 2>&1; then
  remote=(--remote-control)
fi

# --effort only with our own model: agy exits on it for a name that ends in one,
# such as gemini-4-neon-low, and for a model that takes none.
model=(--model gemini-4-neon --effort high)
[[ -z $chosen_model ]] || model=(--model "$chosen_model")
for argument; do
  case $argument in
    -model | --model | -model=* | --model=*) model=() ;;
    *) ;;
  esac
done

settings=$(jq -c --arg home "$HOME" --arg cwd "$PWD" -f "$settings_filter" "$config/settings.json")
export XDG_STATE_HOME=$root/xdg-state
if [[ $interactive == true ]]; then
  # `state next` names the relay to a lead that handed its run over. It starts this
  # very program again, by its store path, and ends the supervisor: exec keeps the pid.
  KATEGORY_LAUNCHER=$(realpath "$0")
  export KATEGORY_LAUNCHER KATEGORY_LAUNCHER_PID=$$ AGENT_RELAY=antigravity-relay
else
  # With nobody there agy ends with its answer, so there is no lead to wake.
  export KATEGORY_WAKE=off
fi
# No shell command of an agent runs unless the hooks do.
export BASH_ENV=$config/env.sh

# agy takes the last of a flag given twice, so the user's come after ours.
# --no-server: a running server has another launch's environment.
exec "$python" -E "$programs/supervise.py" --lead "$lead" --state "$state" \
  --runs "$runs" --first-answer "$first_answer" --grace "$grace" \
  -- agy --gemini_dir "$gemini" --agent "$agent" --settings "$settings" --no-server \
  "${model[@]}" "${remote[@]}" -- "$@"
