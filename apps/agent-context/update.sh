# shellcheck shell=bash disable=SC2154 # check.nix sets $built, the lock of what is installed now
# `just agent-context --update [--base <ref>]`: shows what agents read changed
# since the merge base with <ref>, origin/main by default, with the diff of the
# texts themselves, then writes the lock.
#
# It runs from the root of the repository, where `just` starts it. It never
# reads the lock in the working tree, so one holding conflict markers is fine.

lock=apps/agent-context/contexts.lock

usage() {
  echo "usage: just agent-context --update [--base <ref>]" >&2
  exit 2
}

case $# in
  0) base=origin/main ;;
  2)
    [ "$1" = --base ] || usage
    base=$2
    ;;
  *) usage ;;
esac

# In a merge, what the other side changed is not ours to show.
heads=(HEAD)
if git rev-parse --verify --quiet MERGE_HEAD >/dev/null; then heads+=(MERGE_HEAD); fi
fork=$(git merge-base "$base" "${heads[@]}") || {
  # Exit 1 is git's silent answer for no common commit. It names a bad ref itself.
  [ "$?" -ne 1 ] || echo "agent-context: $base and HEAD have no commit in common" >&2
  exit 2
}

old=$(mktemp --suffix=-contexts.lock)
trap 'rm -f "$old"' EXIT
# A merge base from before the lock leaves it empty, which reads as no texts.
if git cat-file -e "$fork:$lock" 2>/dev/null; then git cat-file blob "$fork:$lock" >"$old"; fi

locks=("$old" "$built")
code=0
agent-context diff "$old" "$built" || code=$?
case $code in
  0 | 1) ;;
  # A base lock this version cannot read, as the message just printed says.
  2) locks=("$built") ;;
  *) exit "$code" ;;
esac

keys=$(jq -r '.texts | keys[]' "${locks[@]}")
mapfile -t texts <<<"$keys"
git --no-pager --literal-pathspecs diff --no-ext-diff "$fork" -- "${texts[@]}"

# Not cp, which gives a lock that does not exist yet the store file's read-only
# mode.
cat "$built" >"$lock"
echo "agent-context: wrote $lock"
