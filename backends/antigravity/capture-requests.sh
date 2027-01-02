# shellcheck shell=bash disable=SC2016,SC2154,SC2312
# (A $ in jq's filters and a backtick in sed's are their own. captures.nix sets
# the inputs, and a turn that could not be built is missing from its agent's
# results.)
# Writes what agy sends for each of $names, one a line, to $out/<name>.json: the
# lead and each skill in a run of its own, and every role as a subagent of one
# more lead. That lead waits for each role's report before it spawns the next, so
# no request is lost when it ends. $kernel_lines: name -> the line our hook adds.
#
# Bash and jq, not Haskell: they only pick each request and pass its rows on raw,
# and fail on a part they do not know. Delivery.hs does all parsing of our texts.
#
# On PATH: what the prelude needs, and `state`.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

# What the capture's agent is asked. The full stop keeps a name from matching a
# longer one: `role/reviewer`, `role/reviewer-tests`.
brief() {
  echo "Capture $1."
}

# What a role answers. Not in its brief, so the lead can wait for it.
report() {
  echo "Received $1."
}

# The parts of a skill too long for one file, as its SKILL.md names them: none
# for any other skill.
parts_of() {
  sed -n 's|^[0-9]*\. `\(/.*/references/FULL-[0-9]*\.md\)`$|\1|p' "$config/kit/skills/$1/SKILL.md"
}

# write_capture <name> <results>: the agent's first request that holds so many
# tool results, as what Delivery.hs in apps/agent-context parses. Each text and
# each result is one message, in agy's order. The calls are the script's own, and
# agy signs each with a `thoughtSignature`.
write_capture() {
  local brief
  brief=$(brief "$1")
  mkdir -p "$out/${1%/*}"
  jq -n -c -e --arg flavor "$flavor" --arg name "$1" --argjson results "$2" \
    --arg brief "$brief" --argjson kernel_lines "$kernel_lines" '
    def message($role):
      del(.thoughtSignature)
      | keys as $kinds
      | if $kinds == ["text"] then {$role, text}
        elif $kinds == ["functionCall"] then empty
        elif $kinds == ["functionResponse"] then
          .functionResponse.response
          | if keys == ["output"] then {$role, text: .output}
            else error("a tool failed: \(tojson[:500])") end
        else error("a part of an unknown kind: \($kinds)") end;
    def tool:
      if keys == ["description", "name", "parametersJsonSchema"]
      then {name, description, schema: .parametersJsonSchema}
      else error("a tool with unknown fields: \(keys)") end;
    first(inputs
      | select(.brief | contains($brief))
      | select([.contents[].parts[] | select(has("functionResponse"))] | length == $results))
    | {
        $flavor,
        $name,
        system: [.system],
        messages: [.contents[] | .role as $role | .parts[] | message($role)],
        tools: (.tools | map(tool)),
        sent: [
          {owner: "brief", text: $brief},
          ($kernel_lines[$name] // empty | {owner: "kernel", text: .})
        ]
      }' "$work/requests" >"$out/$1.json" || fail "$1: no capture"
}

readarray -t names < <(printf %s "$names")

roles_brief="Spawn every role."
last_turn='{"text": "CAPTURED"}'
agents=()
spawns=()
# The report the next turn of the roles' lead waits for.
reported=
after_report() {
  jq -c --arg reported "$reported" 'if $reported == "" then . else . + {after: $reported} end'
}
for name in "${names[@]}"; do
  case $name in
    role/*)
      spawns+=("$(spawn_turn "${name#role/}" "$(brief "$name")" | after_report)")
      reported=$(report "$name")
      agents+=("$(agent "$(brief "$name")" "$(jq -cn --arg text "$reported" '{$text}')")")
      ;;
    skill/*)
      readarray -t parts < <(parts_of "${name#skill/}")
      reads=()
      for part in "${parts[@]}"; do
        reads+=("$(read_turn "$part")")
      done
      agents+=("$(agent "$(brief "$name")" "${reads[@]}" "$last_turn")")
      ;;
    lead/plain | lead/headless)
      agents+=("$(agent "$(brief "$name")" "$last_turn")")
      ;;
    *) fail "no way to capture $name" ;;
  esac
done
agents+=("$(agent "$roles_brief" "${spawns[@]}" "$(after_report <<<"$last_turn")")")
write_script "${agents[@]}"
start_model "$work/script.json"

scripted_run "$roles_brief"
for name in "${names[@]}"; do
  case $name in
    role/*)
      write_capture "$name" 0
      ;;
    skill/*)
      scripted_run "/${name#skill/} $(brief "$name")"
      write_capture "$name" "$(parts_of "${name#skill/}" | wc -l)"
      ;;
    *)
      scripted_run "$(brief "$name")"
      write_capture "$name" 0
      ;;
  esac
done
