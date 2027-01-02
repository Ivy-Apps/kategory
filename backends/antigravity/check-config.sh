# shellcheck shell=bash
# checks.antigravity-config on one built config folder: what only the files show,
# as tools/relocate changes their sizes, and what agy says nothing about.
#
# Usage: check-config.sh <config folder> <target>...
# Each target is a path in the folder that one of its files names. The limits
# are $SKILL_BYTES, $PART_LINES and $PART_BYTES, from budget/. On PATH: jq.
set -euo pipefail
shopt -s nullglob
folder=$1
shift

failed=0
fail() {
  echo "ERROR: $folder: $1" >&2
  failed=1
}

# The whole file, a little stricter than agy, which counts the body alone.
skills=("$folder"/kit/skills/*/SKILL.md)
[ ${#skills[@]} -gt 0 ] || fail "no skills"
for skill in "${skills[@]}"; do
  size=$(wc -c <"$skill")
  [ "$size" -lt "$SKILL_BYTES" ] || fail "$skill: $size bytes, not under $SKILL_BYTES"
done

# As agy's read_file prints a part, with no newline after the last line.
parts=("$folder"/kit/skills/*/references/FULL-*.md)
[ ${#parts[@]} -gt 0 ] || fail "no skill in parts"
for part in "${parts[@]}"; do
  counts=$(awk '{ print NR ": " $0 }' "$part" | wc -lc)
  read -r lines size <<<"$counts"
  size=$((size - 1))
  [ "$lines" -le "$PART_LINES" ] || fail "$part: $lines lines, over $PART_LINES"
  [ "$size" -le "$PART_BYTES" ] || fail "$part: $size bytes as printed, over $PART_BYTES"
  # As relocated, and in backquotes: the whole path, not the start of another.
  grep -qF "\`$part\`" "${part%/references/*}/SKILL.md" || fail "$part: its SKILL.md does not name it"
done

for target in "$@"; do
  [ -e "$folder/$target" ] || fail "a file names $target, which is missing"
done

unfilled=$(grep -rlF '@out@' "$folder" || true)
[ -z "$unfilled" ] || fail "@out@ is left in: $unfilled"

# Each agent's hook lines name that agent and their own event, and a time limit.
agent_files=("$folder"/kit/roles/agents/*.md)
[ ${#agent_files[@]} -gt 0 ] || fail "no agents"
for file in "${agent_files[@]}"; do
  agent=$(basename "$file" .md)
  jq -e --arg agent "$agent" '
    .kategory
    | keys == ["PostToolUse", "PreInvocation", "PreToolUse", "SessionStart", "Stop"]
    and all(to_entries[]; .key as $event
      | [.value[] | .hooks[]? // .]
      | length == 1 and all(.[];
          (.command | contains(" \($agent) \($event)"))
          and (.timeout | type == "number" and . == floor)))
  ' "$folder/hooks/$agent/hooks.json" >/dev/null || fail "the hooks of $agent are not one per event, each its own"
done

# As agy runs a hook, from its own folder, on a payload the translator fails on:
# a tool call is denied, a prompt goes through.
line=$(jq -r '.kategory.PreToolUse[0].hooks[0].command' "$folder/hooks/lead/hooks.json")
answer=$(cd "$folder/hooks/lead" && sh -c "$line" <<<broken 2>/dev/null) || fail "a failed tool hook exits $?"
jq -e '.decision == "deny" and .reason != ""' <<<"$answer" >/dev/null || fail "a failed tool hook answers: $answer"
answer=$(cd "$folder/kit" && ./hook <<<broken 2>/dev/null) || fail "a failed prompt hook exits $?"
[ -z "$answer" ] || fail "a failed prompt hook answers: $answer"

# agy would put the plugin's name before each skill's.
named_plugins=$(find "$folder" -name plugins)
[ -z "$named_plugins" ] || fail "a folder is called plugins: $named_plugins"

exit "$failed"
