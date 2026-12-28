#!/usr/bin/env bats
# shellcheck disable=SC2312 # a masked failure fails the assertion around it
# factory-link-skills. Some tests race a reader against the writers, which pins
# that a relink updates ~/.claude/skills in place; each has its own world and
# its own reader.

load ../../../tools/shell-check/test_helper

# Two farms holding the same skill, as two generations do.
setup() {
  work=$BATS_TEST_TMPDIR
  export HOME="$work/home"
  skills="$HOME/.claude/skills"
  mkdir -p "$skills" "$work/farm-a/alpha" "$work/farm-a/beta" "$work/farm-b/alpha"
  script_on_path factory-link-skills "$BATS_TEST_DIRNAME/link-skills.sh"
}
teardown() { stop_background; }

# A reader: touches $1 whenever the rest of its arguments fail, until the test
# ends.
flag_unless() {
  local flag=$1
  shift
  while true; do
    "$@" || touch "$flag"
  done
}

lists_a_skill() { [ -n "$(ls -A "$skills")" ]; }

@test "factory-link-skills: overlapping runs all succeed, and a reader never sees none" {
  factory-link-skills "$work/farm-a"
  in_background flag_unless "$work/skills-empty" lists_a_skill
  reader=$!

  (
    for _ in $(seq 200); do
      { factory-link-skills "$work/farm-a" || touch "$work/link-failed"; } 2>/dev/null &
      { factory-link-skills "$work/farm-b" || touch "$work/link-failed"; } 2>/dev/null &
    done
    wait
  )

  alive "$reader" || fail "the reader died"
  stop_background
  [ ! -e "$work/link-failed" ] || fail "a link run aborted while another ran"
  [ ! -e "$work/skills-empty" ] || fail "a reader saw ~/.claude/skills empty"
  [ -z "$(find "$HOME/.claude" -maxdepth 1 -name '.skills.??????')" ] || fail "a scratch directory was left behind"
}

@test "factory-link-skills: a reader holding the directory open still lists every skill" {
  factory-link-skills "$work/farm-a"
  exec 7<"$skills"

  factory-link-skills "$work/farm-b"
  factory-link-skills "$work/farm-a"

  [ -n "$(ls -A /proc/self/fd/7/ 2>/dev/null)" ] || fail "a relink emptied a directory a reader had open"
  exec 7<&-
}

@test "factory-link-skills: keeps the directory Claude Code syncs skills into" {
  mkdir -p "$skills/synced/remote-skill"

  factory-link-skills "$work/farm-a"
  factory-link-skills "$work/farm-b"

  [ -d "$skills/synced/remote-skill" ] || fail "a relink deleted the synced skills"
}
