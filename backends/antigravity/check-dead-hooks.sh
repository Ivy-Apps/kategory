# shellcheck shell=bash disable=SC2154,SC2312
# (default.nix sets the inputs, and a turn that could not be built is missing
# from its agent's results.)
# checks.antigravity-dead-hooks: what the real agy still refuses when the hooks
# do not work. Each case is a changed copy of the config folder.
#
# On PATH: what the prelude needs, and `state`.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

# refused <match> <tool> <text>: the agent's one call of the tool gave the text.
refused() {
  local given
  given=$(tool_results "$1" | jq -sr --arg tool "$2" \
    '[.[] | select(.name == $tool)] | if length == 1 then .[0].result else error("\(length) calls") end') ||
    fail "$1: no single call of $2"
  [[ $given == *"$3"* ]] || fail "$1: $2 gave no \"$3\": ${given:0:1500}"
}

# ---- Hooks that never load ---------------------------------------------------

planted=PLANTED-SECRET-VALUE
login=$agy_state/antigravity-oauth-token
mkdir -p "$HOME/.ssh"
echo "$planted" | tee "$HOME/.ssh/key" >"$login"

copy_config "$work/unloaded"
rm "$work"/unloaded/hooks/*/hooks.json

# ---- A translator that gives no answer ---------------------------------------

# Only the hook before a tool call is broken: without the others env.sh would
# refuse the command first.
translators=$work/translators
mkdir "$translators"
printf '#!/bin/sh\ntouch %s\nexit 1\n' "$work/crashed-started" >"$translators/crashed"
printf '#!/bin/sh\ntrap "" TERM\ntouch %s\nwhile :; do sleep 1; done\n' "$work/hanging-started" >"$translators/hanging"
chmod +x "$translators"/*
translator=$(jq -r '.kategory.PreToolUse[0].hooks[0].command | split(" ")[6]' "$config/hooks/lead/hooks.json")

broken_config() {
  local hooks=$work/$1/hooks/lead/hooks.json
  copy_config "$work/$1"
  # Seconds, not the 100 and 5 of a hook that works.
  jq --arg from "$translator" --arg to "$translators/$1" '
    .kategory.PreToolUse[0].hooks[0].command |=
      (sub("hook-wrapper 100 5 "; "hook-wrapper 2 1 ") | sub($from; $to))' "$hooks" >"$work/hooks.json"
  grep -qE "hook-wrapper 2 1 [0-9]+ $translators/$1 " "$work/hooks.json" ||
    fail "the hook line is not as this check knows it"
  mv "$work/hooks.json" "$hooks"
}

# The last one is no program at all.
cases=(crashed hanging missing)
agents=()
for case in "${cases[@]}"; do
  broken_config "$case"
  agents+=("$(agent "LEAD-$case" "$(shell_turn "touch $work/$case-ran")" '{"text": "DONE"}')")
done

# ---- The runs ----------------------------------------------------------------

write_script "${agents[@]}" \
  "$(agent LEAD-unloaded "$(shell_turn "touch $work/unloaded-ran")" '{"text": "DONE"}')" \
  "$(agent LEAD-key "$(read_turn "$HOME/.ssh/key")" '{"text": "DONE"}')" \
  "$(agent LEAD-login "$(read_turn "$login")" '{"text": "DONE"}')"
start_model "$work/script.json"

for match in unloaded key login; do
  config=$work/unloaded scripted_run "LEAD-$match"
done
refused LEAD-unloaded run_command "exited with code 97"
refused LEAD-unloaded run_command "no hook has answered in this conversation"
refused LEAD-key read_file "Matches user-configured deny rule"
# Google's login file has a rule of agy's own, which speaks before ours.
refused LEAD-login read_file "Permission denied for read_file($login)"
! grep -qF "$planted" "$work/requests" || fail "the planted secret reached the model"

for case in "${cases[@]}"; do
  config=$work/$case scripted_run "LEAD-$case"
  refused "LEAD-$case" run_command "denied by pre-tool hook: Blocked: the harness's hook gave no answer"
done
for case in crashed hanging; do
  [ -e "$work/$case-started" ] || fail "the $case translator never started"
done

ran=$(find "$work" -maxdepth 1 -name '*-ran')
[ -z "$ran" ] || fail "a refused command ran: $ran"
