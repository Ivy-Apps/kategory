#!/usr/bin/env bash
# The skill's command, filled in as the skill says, must pass the user's words
# on whole and run nothing in them.
set -uo pipefail

dir=$(mktemp -d) || exit 125
export dir
command=$(grep -m 1 '^state answer "K52 A' skills/chief/references/answers.md) || exit 125
# shellcheck disable=SC2016 # the words are the user's, not for this shell
words='use `touch "$dir/ran"` in $HOME'
# Only words in single quotes can hold a ', written as the skill then says.
if [[ $command == *"--said '"* ]]; then
  words="don't $words"
  typed=${words//\'/\'\\\'\'}
else
  typed=$words
fi
line=${command/"<the user's words>"/"$typed"}
said=$(bash -c 'state() { printf "%s" "${@: -1}"; }'$'\n'"$line") || exit 125
echo "typed: $words"
echo "said:  $said"
if [ -e "$dir/ran" ]; then echo "the words ran a command"; fi

[ "$said" = "$words" ] && [ ! -e "$dir/ran" ] || exit 1
