#!/usr/bin/env bash
# seed.sh <pair's folder> <bug|twin> <dir>
#
# Builds the small repository of one side of a pair in <dir>, which it makes:
# `main` holds the base, the branch `change` the change under review, its commit
# named as the made-up pull request is. No remote, and nothing of the caller's
# git config. The dates are pinned, so one side has the same commits each time.
#
# On PATH: git and jq.
set -euo pipefail

usage() {
  echo "usage: seed.sh <pair's folder> <bug|twin> <dir>" >&2
  exit 2
}

[[ $# == 3 ]] || usage
pair=$1 dir=$3
case $2 in
  bug) change=$pair/bug.patch ;;
  twin) change=$pair/fixed.patch ;;
  *) usage ;;
esac
title=$(jq -er .title "$pair/case.json")

export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
# As in make_world of drive.sh.
export GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=maintenance.auto GIT_CONFIG_VALUE_0=false
export GIT_AUTHOR_NAME=dev GIT_AUTHOR_EMAIL=dev@example.invalid
export GIT_COMMITTER_NAME=dev GIT_COMMITTER_EMAIL=dev@example.invalid
export GIT_AUTHOR_DATE=2026-01-05T09:00:00Z GIT_COMMITTER_DATE=2026-01-05T09:00:00Z

commit() { # <patch> <subject>
  git -C "$dir" apply --index --whitespace=nowarn - <"$1"
  git -C "$dir" commit -q -m "$2"
}

git init -q --initial-branch=main "$dir"
commit "$pair/base.patch" "Initial commit"
git -C "$dir" checkout -q -b change
commit "$change" "$title"
