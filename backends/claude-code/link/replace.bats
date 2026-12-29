#!/usr/bin/env bats
# shellcheck disable=SC2312 # a masked failure fails the assertion around it

load ../../../tools/shell-check/test_helper

setup() {
  dir="$BATS_TEST_TMPDIR/dir"
  source="$BATS_TEST_TMPDIR/source"
  target="$dir/target"
  mkdir "$dir"

  # Read-only, as in the store.
  echo new >"$source"
  chmod 444 "$source"
}

teardown() { stop_background; }

replace() {
  bash -euo pipefail -c 'source "$1"; replace_file "$2" "$3"' _ \
    "$BATS_TEST_DIRNAME/replace.sh" "$source" "$target"
}

@test "a missing target is created, private to the user" {
  replace

  [ "$(cat "$target")" = new ]
  [ "$(stat -c %a "$target")" = 600 ]
}

@test "a read-only target is replaced, private to the user" {
  echo old >"$target"
  chmod 444 "$target"

  replace

  [ "$(cat "$target")" = new ]
  [ "$(stat -c %a "$target")" = 600 ]
}

@test "a target that is a link is replaced, and what it points at stays" {
  echo elsewhere >"$BATS_TEST_TMPDIR/elsewhere"
  ln -s "$BATS_TEST_TMPDIR/elsewhere" "$target"

  replace

  [ ! -L "$target" ]
  [ "$(cat "$target")" = new ]
  [ "$(cat "$BATS_TEST_TMPDIR/elsewhere")" = elsewhere ]
}

@test "a reader sees the whole old file until the whole new one is there" {
  echo old >"$target"
  source="$BATS_TEST_TMPDIR/fifo"
  mkfifo "$source"
  in_background replace

  write_half "$source" 'first half, ' "$dir"
  [ "$(cat "$target")" = old ]

  finish_write 'second half'
  [ "$(cat "$target")" = 'first half, second half' ]
}

@test "an unreadable source fails, the target untouched and nothing left beside it" {
  echo old >"$target"
  source="$BATS_TEST_TMPDIR/missing"

  run replace

  [ "$status" -ne 0 ]
  [ "$(cat "$target")" = old ]
  [ "$(ls -A "$dir")" = target ]
}
