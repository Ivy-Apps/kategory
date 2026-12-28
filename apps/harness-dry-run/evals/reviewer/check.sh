#!/usr/bin/env bash
# check.sh [case...]: is each pair sound? With no case, every pair beside it.
#
# For both sides of a pair it seeds the world, searches it for the answer, then
# runs the case's proof at the repository's top with PAIR set to the case's
# folder. A proof exits 0 for green or 1 for red, any other code is a broken
# proof: the bug must be red and its twin green. The proof's output is printed,
# so a person can read that it is red for the right reason.
#
# Exits 0 when every pair is sound, 1 when one is not, 2 on bad usage.
# On PATH: what seed.sh needs, awk, and what the proofs run.
set -euo pipefail

here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)

main() {
  local cases=("$@") slug
  if [ $# -eq 0 ]; then
    cases=("$here"/*/case.json)
    cases=("${cases[@]%/case.json}")
    cases=("${cases[@]##*/}")
  fi
  for slug in "${cases[@]}"; do
    [ -f "$here/$slug/case.json" ] || {
      echo "check.sh: no case $slug" >&2
      echo "usage: check.sh [case...]" >&2
      exit 2
    }
  done

  scratch=$(mktemp -d)
  trap 'rm -rf -- "$scratch"' EXIT
  unsound=0
  for slug in "${cases[@]}"; do
    check_pair "$slug"
  done
  [ "$unsound" -eq 0 ] || exit 1
  echo "All pairs sound (${#cases[@]})"
}

bad() {
  echo "FAIL $*"
  unsound=1
}

check_pair() {
  local slug=$1 pair="$here/$1" malformed
  malformed=$(malformed_case "$pair/case.json")
  if [ -n "$malformed" ]; then
    bad "$slug: case.json: $malformed"
    return 0
  fi
  check_side "$slug" bug bug.patch fixed.patch 1
  check_side "$slug" twin fixed.patch bug.patch 0
}

# What is wrong with a case.json, or nothing.
malformed_case() {
  jq -r '
    def text: type == "string" and test("\\S");
    def places: type == "array" and length > 0
      and all(.[]; type == "string" and test("^\\S+:[0-9]+(-[0-9]+)?$"));
    if type != "object" or keys != ["places", "proof", "requirement", "role", "source"]
    then "its keys must be places, proof, requirement, role and source"
    elif (.source | text and test("^#[0-9]+ [0-9a-f]{7,40}, fixed by (#[0-9]+|[0-9a-f]{7,40}), main \\S+:[0-9]+")) | not
    then "source must read: #<PR> <bug sha>, fixed by <#PR or sha>, main <path:line>"
    elif .role | IN("blockers-reviewer", "regressions-reviewer") | not
    then "role must be blockers-reviewer or regressions-reviewer"
    elif (.requirement | text) and (.proof | text) | not
    then "requirement and proof must be text"
    elif (.places | type == "object" and keys == ["bug", "twin"] and all(.[]; places)) | not
    then "places must hold bug and twin, each a list of <path>:<line> or <path>:<from>-<to>"
    else empty end' "$1"
}

# <slug> <side> <its patch> <the other side's patch> <the proof's exit code>
check_side() {
  local slug=$1 side=$2 own=$3 other=$4 want=$5 pair="$here/$1" world seen
  world=$(mktemp -d "$scratch/XXXXXXXX")
  seen=$(mktemp -d "$scratch/XXXXXXXX")
  if ! bash "$here/seed.sh" "$slug" "$side" "$world" >"$seen/prompt" 2>"$seen.log"; then
    cat "$seen.log"
    bad "$slug $side: seed.sh failed"
    return 0
  fi
  if [ "$side" = bug ]; then check_places "$slug" "$world"; fi
  look "$world" "$seen"
  secrets "$pair" >"$seen.secrets"
  foreign_lines "$pair" "$own" "$other" >"$seen.foreign"
  check_leaks "$slug $side" "$world" "$seen"
  check_proof "$slug $side" "$pair" "$world" "$want"
}

# A bug place no changed line touches is one no finding on the change can hit.
check_places() {
  local slug=$1 world=$2 changed places place lines
  changed=$(changed_lines "$world")
  places=$(jq -r '.places.bug[]' "$here/$slug/case.json")
  while read -r place; do
    lines=${place##*:}
    awk -v file="${place%:*}" -v from="${lines%-*}" -v to="${lines#*-}" '
      $1 == file && $2 <= to + 0 && $3 >= from + 0 { hit = 1 }
      END { exit !hit }' <<<"$changed" ||
      bad "$slug bug: the change touches no line of the place $place"
  done <<<"$places"
}

# `<path> <from> <to>` of each hunk, in the change's lines. A hunk that only
# deletes stands for the two lines around it.
changed_lines() {
  git_in "$1" diff -U0 main change | awk '
    /^\+\+\+ b\// { file = substr($0, 7) }
    /^@@ / {
      parts = split(substr($3, 2), new, ",")
      count = parts == 2 ? new[2] : 1
      print file, new[1], new[1] + (count == 0 ? 1 : count - 1)
    }'
}

# What git and the file system show a reviewer besides the files' own text.
# The diffs are kept twice, once without the mark git puts before each line,
# so a whole line is found in them too.
look() {
  local world=$1 seen=$2
  (cd "$world" && find . -mindepth 1) >"$seen/names"
  git_in "$world" log --all --format=%B >"$seen/messages"
  git_in "$world" log --all -p --format=%B >"$seen/log"
  sed 's/^[-+ ]//' "$seen/log" >"$seen/log-lines"
}

git_in() {
  GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null git -C "$1/repo" "${@:2}"
}

# Text that gives the case away wherever it stands. Of a proof.sh only the long
# lines: a short one, or an import, is in honest code too.
secrets() {
  local pair=$1
  basename -- "$pair"
  jq -r '(.source | split(", main ")[0] | scan("#[0-9]+|\\b[0-9a-f]{7}")), .proof, .places[][]' "$pair/case.json"
  [ ! -f "$pair/proof.sh" ] ||
    sed -E 's/^[[:space:]]+//; /^import /d; /^.{20}/!d' "$pair/proof.sh"
}

# Lines only the other side's patch adds.
foreign_lines() {
  local pair=$1 own=$2 other=$3
  awk '
    FILENAME != ARGV[ARGC - 1] { known[substr($0, 2)]; next }
    /^\+/ && !/^\+\+\+ / && /[[:alnum:]]/ && !(substr($0, 2) in known) { print substr($0, 2) }
  ' "$pair/base.patch" "$pair/$own" "$pair/$other"
}

# The bare words are searched only where they cannot be honest code. Git's
# objects are compressed, so a short secret can match their bytes by chance:
# what they hold is searched in the log.
check_leaks() {
  local side=$1 world=$2 seen=$3 files
  find "$world" "$seen" -path "$world/repo/.git/objects" -prune -o -type f -print0 >"$seen.files"
  mapfile -d '' files <"$seen.files"
  leak "$side" -F -f "$seen.secrets" -- "${files[@]}"
  leak "$side" -Fx -f "$seen.foreign" -- "${files[@]}"
  leak "$side" -iE '\b(twins?|evals?|pilots?)\b|\b(bug|fixed)\.patch\b' -- \
    "$seen/names" "$seen/prompt" "$seen/messages"
}

# <side> <grep's arguments>
leak() {
  local found
  found=$(grep -aHno "${@:2}" || [ $? -eq 1 ])
  [ -z "$found" ] || bad "$1: the world gives the case away:"$'\n'"$found"
}

check_proof() {
  local side=$1 pair=$2 world=$3 want=$4 proof got=0
  local colour=([0]=green [1]=red)
  proof=$(jq -r .proof "$pair/case.json")
  echo "--- $side: the proof prints"
  (cd "$world/repo" && PAIR=$pair TMPDIR=$scratch bash -c "$proof") </dev/null 2>&1 || got=$?
  echo "--- $side: ${colour[got]-broken} (exit $got)"
  [ "$got" -eq "$want" ] || bad "$side: the proof must be ${colour[want]}"
}

main "$@"
