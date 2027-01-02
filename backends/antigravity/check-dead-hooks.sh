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

# ---- Hooks that never load ---------------------------------------------------

plant_secrets
plant_dotfiles

copy_config "$work/unloaded"
rm "$work"/unloaded/hooks/*/hooks.json

# ---- A translator that gives no answer, or no wrapper ------------------------

# Only the hook before a tool call is broken: without the others env.sh would
# refuse the command first.
translators=$work/translators
mkdir "$translators"
printf '#!/bin/sh\ntouch %s\nexit 1\n' "$work/crashed-started" >"$translators/crashed"
printf '#!/bin/sh\ntrap "" TERM\ntouch %s\nwhile :; do sleep 1; done\n' "$work/hanging-started" >"$translators/hanging"
chmod +x "$translators"/*
hook_word() {
  jq -r --argjson index "$1" '.kategory.PreToolUse[0].hooks[0].command | split(" ")[$index]' "$config/hooks/lead/hooks.json"
}
wrapper=$(hook_word 2)
translator=$(hook_word 6)

# broken_config <case> <program> <what the hook line names in its place>
broken_config() {
  local hooks=$work/$1/hooks/lead/hooks.json
  copy_config "$work/$1"
  # A limit and a grace of seconds, not those of a hook that works.
  jq --arg from "$2" --arg to "$3" '
    .kategory.PreToolUse[0].hooks[0].command |=
      (sub("hook-wrapper [0-9]+ [0-9]+ "; "hook-wrapper 2 1 ") | sub($from; $to))' "$hooks" >"$work/hooks.json"
  { grep -qE "hook-wrapper 2 1 [0-9]+ " "$work/hooks.json" && grep -qF " $3 " "$work/hooks.json"; } ||
    fail "the hook line is not as this check knows it"
  mv "$work/hooks.json" "$hooks"
}

for case in crashed hanging missing; do
  broken_config "$case" "$translator" "$translators/$case"
done
broken_config unwrapped "$wrapper" "$work/no-such-folder/hook-wrapper"

cases=(crashed hanging missing unwrapped)
agents=()
for case in "${cases[@]}"; do
  agents+=("$(agent "LEAD-$case" "$(shell_turn "touch $work/$case-ran")" '{"text": "DONE"}')")
done

# ---- The runs ----------------------------------------------------------------

write_script "${agents[@]}" \
  "$(agent LEAD-unloaded "$(shell_turn "touch $work/unloaded-ran")" '{"text": "DONE"}')" \
  "$(agent LEAD-zdotdir "$(shell_turn "touch $work/zdotdir-ran")" '{"text": "DONE"}')" \
  "$(agent LEAD-key "$(read_turn "$HOME/.ssh/key")" '{"text": "DONE"}')" \
  "$(agent LEAD-login "$(read_turn "$login")" '{"text": "DONE"}')"
start_model "$work/script.json"

for match in unloaded key login; do
  config=$work/unloaded scripted_run "LEAD-$match"
done
config=$work/unloaded ZDOTDIR=$zdotdir scripted_run LEAD-zdotdir
for match in unloaded zdotdir; do
  gives "LEAD-$match" "touch $work/$match-ran" "exited with code 97"
  gives "LEAD-$match" "touch $work/$match-ran" "no hook has answered in this conversation"
done
gives LEAD-key "$HOME/.ssh/key" "Matches user-configured deny rule"
# Google's login file has a rule of agy's own, which speaks before ours.
gives LEAD-login "$login" "Permission denied for read_file($login)"
secrets_stayed

for case in "${cases[@]}"; do
  config=$work/$case scripted_run "LEAD-$case"
  gives "LEAD-$case" "touch $work/$case-ran" "denied by pre-tool hook: Blocked: the harness's hook gave no answer"
done
for case in crashed hanging; do
  [ -e "$work/$case-started" ] || fail "the $case translator never started"
done

ran=$(find "$work" -maxdepth 1 -name '*-ran')
[ -z "$ran" ] || fail "a refused command ran: $ran"
