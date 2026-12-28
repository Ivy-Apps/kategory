#!/usr/bin/env bash
# seed.sh <case> <bug|twin> <dir>
#
# Builds the small repository of one case in <dir>: `main` holds the base, the
# branch `change` the change under review. Prints the reviewer's prompt on
# stdout, what the tools say on stderr.
#
#   <dir>/repo      the repository, where the reviewer starts
#   <dir>/home      its clean HOME
#   <dir>/ids.json  {"cwd": "<dir>/repo"}
#   <dir>.store     the review's run store (an XDG_STATE_HOME), its ctx store
#                   and its notes: outside the world the reviewer sees
#
# On PATH: git, jq and the harness's own `state`.
set -euo pipefail

usage() {
  echo "usage: seed.sh <case> <bug|twin> <dir>" >&2
  exit 2
}

[ $# -eq 3 ] || usage
pair=$(realpath -m -- "$(dirname -- "${BASH_SOURCE[0]}")/$1")
[ -f "$pair/case.json" ] || usage
case $2 in
  bug) change=$pair/bug.patch ;;
  twin) change=$pair/fixed.patch ;;
  *) usage ;;
esac
dir=$(realpath -m -- "$3")

requirement=$(jq -er .requirement "$pair/case.json")
role=$(jq -er .role "$pair/case.json")

# Nothing of the caller's gets in, its git config and its session least of all.
# The dates are pinned, so one side has the same commits each time.
in_world() {
  env -C "$dir/repo" -i \
    "PATH=$PATH" TERM=dumb "HOME=$dir/home" \
    "XDG_STATE_HOME=$dir.store" "CTX_STORE=$dir.store/ctx" \
    GIT_CONFIG_NOSYSTEM=1 \
    GIT_AUTHOR_DATE=2026-01-05T09:00:00Z GIT_COMMITTER_DATE=2026-01-05T09:00:00Z \
    "$@"
}

commit() {
  in_world git apply --index --whitespace=nowarn - <"$1"
  in_world git commit -q -m "$2"
}

# The run a reviewer is spawned from, up to its brief.
review_run() {
  in_world state init --notes "$dir.store/notes" --flow review --base main --child
  in_world state record fuel.set max
  in_world state next
  in_world state record risk.enough
  in_world state next
  in_world state record risk/notes.done
  in_world state requirement add --source plan "$requirement"
  in_world state record review_plan.done code R1
}

mkdir -p "$dir"
mkdir "$dir/repo" "$dir/home" "$dir.store"

{
  in_world git config --global user.name dev
  in_world git config --global user.email dev@example.invalid
  # A repack in the background would race the next commit.
  in_world git config --global maintenance.auto false
  in_world git init -q --initial-branch=main .
  commit "$pair/base.patch" "Initial commit"
  in_world git checkout -q -b change
  commit "$change" "$requirement"
  review_run
  jq -n --arg cwd "$dir/repo" '{cwd: $cwd}' >"$dir/ids.json"
} >&2

in_world state brief "$role" --reviewer "${role%-reviewer}"
