#!/usr/bin/env bash
# A `chief watch` the kernel refuses did nothing, so the watch that ran before it
# must still run. Needs flock and /proc.
set -uo pipefail

CHIEF_DIR=$(mktemp -d) || exit 125
export CHIEF_DIR
echo run1 >"$CHIEF_DIR/run" || exit 125
trap 'kill $(jobs -p) 2>/dev/null' EXIT

bash chief/chief.sh watch >/dev/null &
for _ in {1..100}; do
  [ -s "$CHIEF_DIR/watch-run1" ] && break
  sleep 0.1
done
[ -s "$CHIEF_DIR/watch-run1" ] || exit 125

status=0
bash chief/chief.sh watch 0123456789abcdef || status=$?
[ "$status" -eq 2 ] || exit 125

sleep 1
running=$(jobs -rp)
echo "watches still running: ${running:-none}"
[ -n "$running" ] || exit 1
