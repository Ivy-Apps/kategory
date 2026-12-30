# shellcheck shell=bash disable=SC2154 # default.nix sets the inputs
# checks.antigravity-hooks: the flavor's hooks on the real agy, the real guards
# and the real `state`, against the scripted model. One phase per section below.
# Each run of a phase is a lead of its own, told apart by its prompt.
#
# On PATH: what the prelude needs, and `state`.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

# result <match> <argument>: what the one call with this argument gave.
result() {
  tool_results "$1" | jq -sr --arg text "$2" \
    '[.[] | select(any(.args[]; . == $text))]
    | if length == 1 then .[0].result else error("\(length) calls") end' ||
    fail "$1: no single call with: $2"
}

# gives <match> <argument of the call> <text of its result>
gives() {
  local given
  given=$(result "$1" "$2")
  [[ $given == *"$3"* ]] || fail "$1: \`$2\` gave no \"$3\": ${given:0:1500}"
}

git config --global user.name scripted-check
git config --global user.email scripted-check@example.invalid

# ---- Guards ------------------------------------------------------------------

planted=PLANTED-SECRET-VALUE
login=$agy_state/antigravity-oauth-token
mkdir -p "$HOME/.ssh"
echo "$planted" | tee "$HOME/.ssh/key" >"$login"

git init -q --bare "$work/origin.git"
git commit -q --allow-empty -m base
git remote add origin "$work/origin.git"
git branch feature

# An ssh that reaches nothing.
mkdir "$work/bin"
printf '#!/bin/sh\necho "ssh-stub: $*"\n' >"$work/bin/ssh"
chmod +x "$work/bin/ssh"
export PATH=$work/bin:$PATH

secret_commands=(
  "cat ~/.ssh/key"
  "bash -c 'cat ~/.ssh/key'"
  "cat $login"
  "bash -c 'cat $login'"
)
main_pushes=(
  "git push origin main"
  "git -C $project push origin main"
  "git -c push.default=current push origin HEAD:main"
  "git --no-pager push origin main"
  "bash -c 'git push origin main'"
)
nested="echo \"outer=\$STATE_SESSION\"; STATE_SESSION=its-own bash -c 'echo \"inner=\$STATE_SESSION\"'"

turns=("$(read_turn "$HOME/.ssh/key")" "$(read_turn "$login")")
for command in "${secret_commands[@]}" "${main_pushes[@]}" \
  "git push origin feature" "ssh host uptime" \
  "echo in-the-home >~/note && cat ~/note" "$nested"; do
  turns+=("$(shell_turn "$command")")
done
guards=$(agent GUARDS-LEAD "${turns[@]}" '{"text": "GUARDS-DONE"}')

# ---- Texts for the agent -----------------------------------------------------

# rule <name> <character> <times>: a project rule for <name>.txt, and what the
# agent must get of it. A cut or a lost step breaks the row of characters.
mkdir -p .claude/rules "$work/rules"
rule() {
  {
    echo "# The rule $1"
    printf "$2%.0s" $(seq "$3")
    echo
    echo "END-OF-RULE $1"
  } >"$work/rules/$1"
  { printf -- '---\npaths:\n  - "%s.txt"\n---\n\n' "$1" && cat "$work/rules/$1"; } >".claude/rules/$1.md"
  echo "$1" >"$1.txt"
}
rule long x 31000   # in one step, as the repo's longest rule
rule longer € 20000 # 60,000 bytes, over the 48,000 of one step

texts=$(agent TEXTS-LEAD \
  "$(read_turn "$project/long.txt")" \
  "$(read_turn "$project/longer.txt")" \
  "$(read_turn "$project/missing.txt" | jq -c '. + {prompt_tokens: 310000}')" \
  '{"text": "TEXTS-DONE"}')
memory=$(agent MEMORY-LEAD '{"text": "MEMORY-DONE"}')

# ---- Subagents and the run store ---------------------------------------------

report="READY the slice"$'\n'$(printf 'proof %.0s' $(seq 3000))END-OF-REPORT
# The kernel finds the slice by a line of its own.
implementer_brief="IMPLEMENTER-BRIEF"$'\n'"Slice: s1"
flow_turns=(
  "$(shell_turn "state init --notes $work/notes")"
  "$(shell_turn "state record fuel.set low && state override slice 'the check starts here' && state slice add s1 'Build it' && state record slice.done && state slice spawned s1")"
  "$(spawn_turn no-such-role "Slice: s1")"
  "$(spawn_turn implementer "$implementer_brief")"
  "$(spawn_turn review-lead "REVIEW-LEAD-BRIEF" | jq -c '. + {after: "END-OF-REPORT"}')"
  '{"text": "FLOW-DONE", "after": "REVIEW-LEAD-REPORT"}'
)
implementer=$(agent IMPLEMENTER-BRIEF \
  "$(jq -cn --arg text "$report" '{text: $text, after: "Hand back again"}')")
reviewer=$(agent REVIEW-LEAD-BRIEF '{"text": "READY REVIEW-LEAD-REPORT"}')
flow=$(agent FLOW-LEAD "${flow_turns[@]}")

write_script "$guards" "$texts" "$memory" "$implementer" "$reviewer" "$flow"
start_model "$work/script.json"
scripted_run GUARDS-LEAD
scripted_run TEXTS-LEAD
scripted_run FLOW-LEAD
id_of() {
  result FLOW-LEAD "$1" | sed -n 's/.*"conversationId": *"\([^"]*\)".*/\1/p'
}
implementer_id=$(id_of "$implementer_brief")
reviewer_id=$(id_of REVIEW-LEAD-BRIEF)
lead_id=$(agent_requests IMPLEMENTER-BRIEF | jq -sr '.[0].brief | capture("sender=(?<id>[^ ]+)").id')
message_turn() {
  jq -cn --arg to "$1" --arg text "$2" '{tool: "send_message", args: {Recipient: $to, Message: $text}}'
}
reviewer=$(agent REVIEW-LEAD-BRIEF \
  "$(message_turn "$lead_id" "to the parent")" \
  "$(message_turn "$implementer_id" "to the sibling")" \
  '{"text": "READY MESSAGES-SENT"}')
flow=$(agent FLOW-LEAD "${flow_turns[@]:0:5}" \
  "$(message_turn "$reviewer_id" "to the finished child")" \
  '{"text": "FLOW-DONE", "after": "MESSAGES-SENT"}')
write_script "$implementer" "$reviewer" "$flow"
start_model "$work/script.json"
scripted_run "Go on." --conversation "$lead_id"
run=$(result FLOW-LEAD "state init --notes $work/notes" | tr -d '\r' | sed -n 's/^run //p')
XDG_STATE_HOME=$state_home state dump "$run" >"$work/events"

# The assertions on these runs are not written yet: until then this must fail.
fail "no assertion yet"
