# shellcheck shell=bash
# shellcheck disable=SC2154 # the shared seed.sh sets run
to_gather
state handover --reason user --summary 'gather is next' --next gather
git worktree add -q -b other "$WORLD/other" main
cd "$WORLD/other" || exit
say "/engineer resume $run"
