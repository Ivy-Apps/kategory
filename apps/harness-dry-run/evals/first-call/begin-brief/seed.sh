# shellcheck shell=bash
to_task
state brief engineer --task t1 >&3
cd "$WORLD/t1" || exit
