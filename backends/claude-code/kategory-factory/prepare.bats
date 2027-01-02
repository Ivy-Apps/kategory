#!/usr/bin/env bats
# shellcheck disable=SC2016 # a stub's body expands when the stub runs
# prepare.sh with the fragments default.nix puts before it, for a user who is
# logged in. check.nix runs the built program for the rest: what it writes in
# the homes, and its refusal when nobody is logged in.

load ../../../tools/shell-check/test_helper

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" homes="$BATS_TEST_TMPDIR/store"
  export claude_bin=claude config_dir=.claude-kategory factory_dir=.factory
  mkdir -p "$HOME" "$homes/new/.claude"
  echo text >"$homes/new/CLAUDE.md"
  echo '{}' >"$homes/new/.claude/settings.json"
  cat "$BATS_TEST_DIRNAME"/{../link/replace.sh,../relay/trust.sh,../relay/session.sh,../kategory/may-serve.sh,prepare.sh} \
    >"$BATS_TEST_TMPDIR/prepare"
}

@test "writes each home that was built, whatever its name" {
  bash -euo pipefail "$BATS_TEST_TMPDIR/prepare"

  diff -r "$homes" "$HOME/.factory"
}

@test "trusts each folder it is given, and no other" {
  stub claude '[ "$*" = "auth status" ] && echo "{\"authMethod\": \"claude.ai\"}"'

  bash -euo pipefail "$BATS_TEST_TMPDIR/prepare" "/a b" /c

  run jq -c '.projects | map_values(.hasTrustDialogAccepted)' "$HOME/.claude-kategory/.claude.json"
  [ "$output" = '{"/a b":true,"/c":true}' ]
}
