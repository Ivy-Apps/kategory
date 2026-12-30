# shellcheck shell=bash disable=SC2154,SC2016,SC2312
# (default.nix sets the inputs, the jq filters have variables of their own, and a
# turn that could not be built is missing from its agent's results.)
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

# injected: stdin less agy's wrapper around each text of a hook, the texts joined.
injected() {
  jq -Rrsj 'split("<SYSTEM_MESSAGE>\nThe following system message was injected by a PreInvocation hook:\n")[1:]
    | map(split("\n</SYSTEM_MESSAGE>")[0]) | add // ""'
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
memory_fits=$(agent MEMORY-FITS '{"text": "MEMORY-DONE"}')
memory_over=$(agent MEMORY-OVER '{"text": "MEMORY-DONE"}')

# memory_file <bytes>: a CLAUDE.md of that size, its last line END-OF-MEMORY.
memory_file() {
  local end=$'\nEND-OF-MEMORY\n'
  printf 'm%.0s' $(seq $(($1 - ${#end}))) >CLAUDE.md
  printf %s "$end" >>CLAUDE.md
}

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

write_script "$guards" "$texts" "$memory_fits" "$memory_over" "$implementer" "$reviewer" "$flow"
start_model "$work/script.json"
scripted_run GUARDS-LEAD
scripted_run TEXTS-LEAD
memory_file 24000
scripted_run MEMORY-FITS
memory_file 24001
scripted_run MEMORY-OVER
rm CLAUDE.md
scripted_run FLOW-LEAD
run=$(result FLOW-LEAD "state init --notes $work/notes" | tr -d '\r' | sed -n 's/^run //p')
# The run store after the hand-backs, and after the messages: one may wake its
# receiver, which then reports again.
XDG_STATE_HOME=$state_home state dump "$run" >"$work/events-handbacks"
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
XDG_STATE_HOME=$state_home state dump "$run" >"$work/events-messages"

# ---- What the guards let through ---------------------------------------------

# Refused by agy's deny rules, before any hook. Google's login file has agy's own.
gives GUARDS-LEAD "$HOME/.ssh/key" "Matches user-configured deny rule"
gives GUARDS-LEAD "$login" "Permission denied for read_file($login)"
for command in "${secret_commands[@]}"; do
  gives GUARDS-LEAD "$command" "denied by pre-tool hook: Blocked: this command names a secret file"
done
! grep -qF "$planted" "$work/requests" || fail "the planted secret reached the model"

for command in "${main_pushes[@]}"; do
  gives GUARDS-LEAD "$command" "Matches user-configured deny rule"
done
branches=$(git -C "$work/origin.git" for-each-ref --format='%(refname:short)')
[ "$branches" = feature ] || fail "the pushes left these branches, not feature alone: $branches"

gives GUARDS-LEAD "ssh host uptime" "ssh-stub: host uptime"
gives GUARDS-LEAD "echo in-the-home >~/note && cat ~/note" "in-the-home"
gives GUARDS-LEAD "$nested" "inner=its-own"
session=$(result GUARDS-LEAD "$nested" | tr -d '\r' | sed -n 's/^outer=//p')
[ -n "$session" ] && [ -e "$state_home/kategory-antigravity/launches/$session" ] ||
  fail "STATE_SESSION is no conversation: $session"

# ---- What texts the agent got ------------------------------------------------

# whole <name> <steps>: the rule arrived in that many steps, and joined is as written.
whole() {
  local given steps rule joined
  given=$(result TEXTS-LEAD "$project/$1.txt")
  steps=$(grep -cF "injected by a PreInvocation hook:" <<<"$given" || true)
  [ "$steps" = "$2" ] || fail "the rule $1 came in $steps steps, not $2"
  rule=$(<"$work/rules/$1")
  joined=$(injected <<<"$given")
  [[ $joined == *"$rule"* ]] || fail "the rule $1 did not arrive whole"
}
whole long 1
whole longer 2
gives TEXTS-LEAD "$project/missing.txt" "file does not exist"
gives TEXTS-LEAD "$project/missing.txt" "Context 310k: hand over now"

# first_request <match>: all the first request of this agent held.
first_request() {
  agent_requests "$1" | jq -sr '.[0] | .system, (.contents[].parts[].text // empty)'
}
too_long="$project/CLAUDE.md is longer than what you were given of it. Read the rest of it"
fits=$(first_request MEMORY-FITS)
over=$(first_request MEMORY-OVER)
[[ $fits == *END-OF-MEMORY* ]] || fail "a CLAUDE.md of 24,000 bytes did not arrive whole"
[[ $fits != *"$too_long"* ]] || fail "a CLAUDE.md of 24,000 bytes is said to be cut"
[[ $over == *"$too_long"* ]] || fail "nothing says that a CLAUDE.md of 24,001 bytes is over the limit"

# ---- What the run store holds ------------------------------------------------

# event <handbacks|messages> <filter>: the run had exactly one such event by then.
event() {
  local count
  count=$(jq -s --arg implementer "$implementer_id" --arg reviewer "$reviewer_id" --arg report "$report" \
    "[.[] | select($2)] | length" "$work/events-$1")
  [ "$count" = 1 ] || fail "$count events, not 1, are: $2"
}

gives FLOW-LEAD no-such-role "Blocked: the role lead may not start the subagent no-such-role"
event handbacks '.type == "tool_denied" and .data.denier.hook == "antigravity-roster"'
roles=$(jq -r 'select(.type == "span_started") | .data.agent_role' "$work/events-messages" | sort -u | xargs)
[ "$roles" = "implementer review-lead" ] || fail "the recorded subagents are: $roles"

# Its first text, WAITING, is refused: one more turn, and the report is recorded whole.
event handbacks '.type == "handback_refused"'
event handbacks '.type == "handback_refused" and .data.agent == $implementer and .data.handback == "WAITING"'
event handbacks '.type == "slice_handed_back" and .data.slice == "s1" and .data.ending == "done"'
event handbacks '.type == "span_ended" and .data.handback == $report'
retries=$(agent_requests IMPLEMENTER-BRIEF |
  jq -s '.[-1].contents | tostring | [scan("Stop hook blocked termination")] | length')
[ "$retries" = 1 ] || fail "the implementer was sent on $retries times, not once"

gives REVIEW-LEAD-BRIEF "to the parent" "Blocked: a subagent does not message its parent"
event messages '.type == "tool_denied" and .data.denier.hook == "antigravity-parent" and .data.agent == $reviewer'
gives REVIEW-LEAD-BRIEF "to the sibling" "Message sent to \"$implementer_id\""
gives FLOW-LEAD "to the finished child" "Message sent to \"$reviewer_id\""
