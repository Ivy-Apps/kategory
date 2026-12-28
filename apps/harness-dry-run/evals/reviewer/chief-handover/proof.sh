#!/usr/bin/env bash
# The handover command of the reference must pass the user's words on as they
# are: words that hold a command in backticks may not run it.
set -uo pipefail

template=$(sed -n 's/^ *\(state handover .*\)$/\1/p' skills/chief/references/handover.md)
[ -n "$template" ] || exit 125
scratch=$(mktemp -d) || exit 125
cd "$scratch" || exit 125

# The backticks are the user's own: they may not expand here.
# shellcheck disable=SC2016
words='The user said: never run `touch ran-it` on the host'
command=${template//<where it stands>/$words}
command=${command//<step>/ask again}

state() {
  printf 'logged: %s\n' "$5"
}
eval "$command" || exit 125

if [ -e ran-it ]; then
  echo "the shell ran the user's words"
  exit 1
fi
