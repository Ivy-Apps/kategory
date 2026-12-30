# shellcheck shell=bash
# checks.antigravity-config on one built config folder: what only the files show,
# as tools/relocate changes their sizes, and what agy says nothing about.
#
# Usage: check-config.sh <config folder> <target>...
# Each target is a path in the folder that one of its files names. The limits
# are $skill_bytes, $part_lines and $part_bytes, from budget/.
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
  [ "$size" -lt "$skill_bytes" ] || fail "$skill: $size bytes, not under $skill_bytes"
done

# As agy's read_file prints a part, with no newline after the last line.
parts=("$folder"/kit/skills/*/references/FULL-*.md)
[ ${#parts[@]} -gt 0 ] || fail "no skill in parts"
for part in "${parts[@]}"; do
  read -r lines size < <(awk '{ print NR ": " $0 }' "$part" | wc -lc)
  size=$((size - 1))
  [ "$lines" -le "$part_lines" ] || fail "$part: $lines lines, over $part_lines"
  [ "$size" -le "$part_bytes" ] || fail "$part: $size bytes as printed, over $part_bytes"
done

for target in "$@"; do
  [ -e "$folder/$target" ] || fail "a file names $target, which is missing"
done

# agy would put the plugin's name before each skill's.
named_plugins=$(find "$folder" -name plugins)
[ -z "$named_plugins" ] || fail "a folder is called plugins: $named_plugins"

exit "$failed"
