# shellcheck shell=bash disable=SC2154 # set by default.nix: the assembled script is checked whole
# opencode-kategory's effect: OpenCode gets its own data, state and cache dirs
# under ~/$kategory_dir and its config dir in the read-only $config_home, so it
# reads and writes nothing of the user's own ~/.config/opencode. The user's
# dirs ride along in $user_xdg_var as one JSON object, for plugin/kategory.js
# to hand back to every shell OpenCode runs.
#
# Untouched: ~/$kategory_dir and the user's dirs. OpenCode and `state` create
# what they need under the moved dirs; nothing here writes a file.
#
# An unset or empty dir is saved as its spec default, the dir gh and git use
# then. On macOS a tool that reads ~/Library unless XDG_CONFIG_HOME is set would
# move to ~/.config in OpenCode's shells; gh and git read ~/.config either way.
#
# KATEGORY_LEAD_MODEL and KATEGORY_WORKER_MODEL, each provider/model, pick the
# models for this launch: the lead's sets the top-level model and every lead
# role's in $role_rungs (JSON, role -> rung), the worker's every other role's. Each applies alone,
# and an empty one is unset. They reach OpenCode as OPENCODE_CONFIG_CONTENT,
# which it merges after every config file, deep-merged into any content the
# caller already set. Checked before anything is exported.
#
# The project's own skills, its .agents/skills by the agentskills.io path,
# ride the same content as `skills.paths`, relative to where OpenCode starts.
# Not when OPENCODE_DISABLE_PROJECT_CONFIG is on, read as OpenCode 1.19.6
# reads it ("1" or "true", any case): the launch does not trust the checkout,
# as `review` does not trust the pull request it reads. The content is the
# one config source that flag does not skip, so the gate is here, at run
# time. Like any `skills.paths` the harness sets, it replaces the caller's.

for var in KATEGORY_LEAD_MODEL KATEGORY_WORKER_MODEL; do
  # A model ID may hold a `/` itself (openrouter/vendor/model): only the
  # provider ends at the first one.
  if ! [[ ${!var:-} =~ ^([^/[:space:]]+/[^[:space:]]+)?$ ]]; then
    echo "$var=${!var} is not provider/model, such as deepseek/deepseek-v4-pro" >&2
    exit 2
  fi
done

disable_project_config=${OPENCODE_DISABLE_PROJECT_CONFIG:-}
case ${disable_project_config,,} in
  1 | true) project_trusted=false ;;
  *) project_trusted=true ;;
esac

# OpenCode also reads JSONC content, which jq cannot merge into. With no model
# to set, such content passes as given, and the project's skills stay out.
if [[ -n ${KATEGORY_LEAD_MODEL:-}${KATEGORY_WORKER_MODEL:-} ]] ||
  { [[ $project_trusted == true ]] && jq empty <<<"${OPENCODE_CONFIG_CONTENT:-}" 2>/dev/null; }; then
  OPENCODE_CONFIG_CONTENT=$(jq -cn --argjson rungs "$role_rungs" --argjson trusted "$project_trusted" \
    --arg lead "${KATEGORY_LEAD_MODEL:-}" --arg worker "${KATEGORY_WORKER_MODEL:-}" '
      ({lead: $lead, worker: $worker} | with_entries(select(.value != ""))) as $models
      | ($rungs | with_entries(select($models[.value]) | .value = {model: $models[.value]})) as $agents
      | (env.OPENCODE_CONFIG_CONTENT // "" | if . == "" then {} else fromjson end)
        * (if $models.lead then {model: $models.lead} else {} end)
        * (if $agents == {} then {} else {agent: $agents} end)
        * (if $trusted then {skills: {paths: [".agents/skills"]}} else {} end)')
  export OPENCODE_CONFIG_CONTENT
fi

user_xdg=()
for var in "${!user_xdg_defaults[@]}"; do
  user_xdg+=(--arg "$var" "${!var:-$HOME/${user_xdg_defaults[$var]}}")
done
saved=$(jq -cn '$ARGS.named' "${user_xdg[@]}")
export "$user_xdg_var=$saved"

for var in "${!moved_xdg[@]}"; do
  export "$var=$HOME/$kategory_dir/${moved_xdg[$var]}"
done
export XDG_CONFIG_HOME=$config_home

exec opencode "$@"
