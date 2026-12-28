#!/usr/bin/env bats
# The em-dash fixer. The em-dash is spelled as bytes so the fixer, run by
# `nix fmt` over this file, leaves the suite intact.

load ../shell-check/test_helper.bash

setup() {
  script_on_path em-dash-fix "$BATS_TEST_DIRNAME/em-dash-fix.sh"
  cd "$BATS_TEST_TMPDIR" || return
  em_dash=$'\xe2\x80\x94'
}

@test "each em-dash becomes a hyphen" {
  printf 'a %s b %s c\nd%se\n' "$em_dash" "$em_dash" "$em_dash" >dashed.md
  em-dash-fix dashed.md
  printf 'a - b - c\nd-e\n' >want.md
  cmp want.md dashed.md
}

@test "a file without an em-dash keeps its bytes and its mtime" {
  printf 'a - b\n' >clean.md
  cp clean.md before.md
  touch -d '2000-01-01 00:00:00' clean.md
  stamp=$(stat -c %y clean.md)
  printf '%s\n' "$em_dash" >dashed.md
  em-dash-fix clean.md dashed.md
  cmp before.md clean.md
  run stat -c %y clean.md
  [ "$output" = "$stamp" ]
  grep -qx -- '-' dashed.md
}

@test "a binary file is left alone" {
  printf '\0%s\n' "$em_dash" >blob.bin
  cp blob.bin before.bin
  em-dash-fix blob.bin
  cmp before.bin blob.bin
}

@test "a file name with spaces is fixed" {
  printf '%s\n' "$em_dash" >'two words.md'
  em-dash-fix 'two words.md'
  grep -qx -- '-' 'two words.md'
}

@test "no match is nothing to do" {
  printf 'clean\n' >clean.md
  run em-dash-fix clean.md
  [ "$status" -eq 0 ]
  [ -z "$output" ]
}

@test "no files is nothing to do" {
  run em-dash-fix
  [ "$status" -eq 0 ]
  [ -z "$output" ]
}

@test "a missing file fails with grep's status and leaves a dashed file beside it alone" {
  printf '%s\n' "$em_dash" >dashed.md
  cp dashed.md before.md
  run em-dash-fix dashed.md missing.md
  [ "$status" -eq 2 ]
  cmp before.md dashed.md
}
