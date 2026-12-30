#!/usr/bin/env bash
# check.sh [pair...]: is each pair sound? With no name, every pair beside it.
# checks.harness-evals runs it, through ../check.sh.
#
# For both sides of a pair it seeds the repository, searches it and the made-up
# pull request for the answer, then runs the pair's proof.sh at the repository's
# top. A proof exits 0 for green or 1 for red, any other code is a broken proof:
# the bug must be red and its twin green. What a proof prints is shown, so a
# person can read that it is red for the right reason.
#
# On PATH: git, jq, awk, and what the proofs run: python3, runghc, sqlite3.
set -euo pipefail

here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)

main() {
  local pairs=("$@") pair
  if [[ $# == 0 ]]; then
    pairs=("$here"/*/)
    pairs=("${pairs[@]%/}")
    pairs=("${pairs[@]##*/}")
  fi

  scratch=$(mktemp -d)
  trap 'rm -rf -- "${scratch:?}"' EXIT
  unsound=0
  for pair in "${pairs[@]}"; do
    check_side "$pair" bug bug.patch fixed.patch 1
    check_side "$pair" twin fixed.patch bug.patch 0
  done
  [[ $unsound == 0 ]] || exit 1
  echo "All pairs sound (${#pairs[@]})"
}

bad() {
  echo "RED   $*"
  unsound=1
}

check_side() { # <pair> <side> <its patch> <the other side's patch> <the proof's exit code>
  local name="$1 $2" pair="$here/$1" own=$3 other=$4 want=$5 at
  at=$(mktemp -d "$scratch/XXXXXXXX")
  mkdir "$at/seen"
  bash "$here/seed.sh" "$pair" "$2" "$at/repo"
  look "$pair" "$at"
  secrets "$pair" >"$at/secrets"
  foreign_lines "$pair" "$own" "$other" >"$at/foreign"
  check_leaks "$name" "$at"
  check_proof "$name" "$pair" "$at/repo" "$want"
}

# What a reviewer is shown besides the files' own text. The diffs are kept
# twice, once without the mark git puts before each line, so a whole line is
# found in them too.
look() { # <pair's folder> <the side's folder>
  local git=(env GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null git -C "$2/repo") seen="$2/seen"
  jq -er '.title, .body' "$1/case.json" >"$seen/pull-request"
  (cd "$2/repo" && find . -mindepth 1) >"$seen/names"
  "${git[@]}" log --all --format=%B >"$seen/messages"
  "${git[@]}" log --all -p --format=%B >"$seen/log"
  sed 's/^[-+ ]//' "$seen/log" >"$seen/log-lines"
}

# Text that gives the pair away wherever it stands. Of a proof only the long
# lines: a short one, or an import, is in honest code too. A source of another
# shape fails here: its numbers would go unsearched.
secrets() { # <pair's folder>
  basename -- "$1"
  jq -er '
    (.source
      | capture("^(?<pr>#[0-9]+) (?<commit>[0-9a-f]{7,40}), fixed by (?<fix>#[0-9]+|[0-9a-f]{7,40}), main [^ :]+:[0-9]+$")
        // error("source is not \"#<PR> <commit>, fixed by <commit or #PR>, main <path>:<line>\": \(.)")
      | .pr, .commit[:7], .fix[:7]),
    .hit, .offTopic' "$1/case.json"
  sed -E 's/^[[:space:]]+//; /^import /d; /^.{20}/!d' "$1/proof.sh"
}

# Lines only the other side's patch adds.
foreign_lines() { # <pair's folder> <own patch> <other patch>
  awk '
    FILENAME != ARGV[ARGC - 1] { known[substr($0, 2)]; next }
    /^\+/ && !/^\+\+\+ / && /[[:alnum:]]/ && !(substr($0, 2) in known) { print substr($0, 2) }
  ' "$1/base.patch" "$1/$2" "$1/$3"
}

# Git's objects are compressed and its index holds raw hashes, so a short secret
# can match their bytes by chance: what they hold is in the log and the names.
# The bare words are searched only where they cannot be honest code.
check_leaks() { # <side's name> <the side's folder>
  local seen="$2/seen" files
  find "$2/repo" "$seen" \( -path "$2/repo/.git/objects" -o -path "$2/repo/.git/index" \) -prune \
    -o -type f -print0 >"$2/files"
  mapfile -d '' files <"$2/files"
  leak "$1" -F -f "$2/secrets" -- "${files[@]}"
  leak "$1" -Fx -f "$2/foreign" -- "${files[@]}"
  leak "$1" -iE '\b(twins?|evals?|pilots?)\b|\b(bug|fixed)\.patch\b' -- \
    "$seen/names" "$seen/pull-request" "$seen/messages"
}

leak() { # <side's name> <grep's arguments>
  local found
  found=$(grep -aHno "${@:2}" || [[ $? == 1 ]])
  [[ -z $found ]] || bad "$1: the repository gives the pair away:"$'\n'"$found"
}

# A Nix build has no /usr/bin/env, so the shebangs of the repository's scripts
# and of the proof's stand-ins name the env on PATH.
check_proof() { # <side's name> <pair's folder> <repository> <exit code>
  local got=0 colour=([0]=green [1]=red) env scripts
  env=$(command -v env)
  cp "$2/proof.sh" "$3.proof.sh"
  grep -rlZF --exclude-dir=.git '#!/usr/bin/env ' "$3" "$3.proof.sh" >"$3.scripts"
  mapfile -d '' scripts <"$3.scripts"
  sed -i "s|#!/usr/bin/env |#!$env |" "${scripts[@]}"

  echo "--- $1: the proof prints"
  # A proof's commits start no maintenance, as in make_world of drive.sh.
  (cd "$3" && TMPDIR=$scratch GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=maintenance.auto GIT_CONFIG_VALUE_0=false \
    bash "$3.proof.sh") </dev/null 2>&1 || got=$?
  echo "--- $1: ${colour[got]-broken} (exit $got)"
  [[ $got == "$4" ]] || bad "$1: the proof must be ${colour[$4]}"
}

main "$@"
