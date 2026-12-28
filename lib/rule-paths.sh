# shellcheck shell=bash
# Fails unless each rule file in "$@" has a `paths:` list whose every glob
# matches a file. A rule with a dead glob never loads, and nothing says so.
# Run it from the repository root, where the globs start.
#
# Stricter than Claude Code on two shapes no rule uses, `{a,b}` and a bare file
# name found only in a subfolder: both read as dead here.

# Not `compgen -G`: it ignores globstar. No IFS: a glob with a space is one word.
# dotglob: Claude Code's wildcards reach .github/ and the like too.
shopt -s globstar nullglob dotglob
IFS=

# Whether glob $1 matches a file, not only folders.
matches_file() {
  local hit
  # shellcheck disable=SC2231 # unquoted, so that it expands
  for hit in $1; do
    [ ! -f "$hit" ] || return 0
  done
  return 1
}

failed=0
for rule in "$@"; do
  globs=$(yq --front-matter=extract '.paths[]' "$rule") || globs=
  if [ -z "$globs" ]; then
    echo "ERROR: $rule has no readable paths: list" >&2
    failed=1
    continue
  fi
  while read -r glob; do
    matches_file "$glob" || {
      echo "ERROR: $rule: no file matches $glob" >&2
      failed=1
    }
  done <<<"$globs"
done
[ "$failed" -eq 0 ]
