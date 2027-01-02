#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2154 # a stub's body expands when the stub runs, and bats sets stderr
# may-serve.sh, with Claude Code's answer about the login as a stand-in.

load ../../../tools/shell-check/test_helper

setup() {
  export WORK="$BATS_TEST_TMPDIR" claude_bin=claude
  export CLAUDE_CONFIG_DIR="$WORK/config"
  mkdir "$CLAUDE_CONFIG_DIR"
  # Its exit code says no more than its answer does.
  stub claude '[ "$*" = "auth status" ] && printf "{\"authMethod\": \"%s\"}\n" "$AUTH_METHOD"'
}

# The function $1 with the arguments after it, as a script runs it.
may_serve() {
  bash -euo pipefail -c '
    refuse() { printf "%s\n" "$@" >&2; exit 1; }
    claude=(claude) end_seconds=0
    source "$1/../relay/trust.sh"
    source "$1/../relay/session.sh"
    source "$1/may-serve.sh"
    shift
    "$@"' _ "$BATS_TEST_DIRNAME" "$@"
}

@test "a claude.ai login may serve" {
  AUTH_METHOD=claude.ai may_serve need_login
}

@test "an API key is refused, with how to fix it" {
  AUTH_METHOD=api_key run --separate-stderr may_serve need_login

  [ "$status" -eq 1 ]
  [[ $stderr == *"An API key or a provider such as Bedrock does not work here: unset it first."* ]]
}

@test "a folder that is trusted already costs no write" {
  may_serve trust_folder /a
  chmod 500 "$CLAUDE_CONFIG_DIR"

  may_serve trust_folder /a

  chmod 700 "$CLAUDE_CONFIG_DIR"
}

# Claude Code writes an older copy of its file over the first $1 writes to it.
written_over() {
  REAL_MV=$(command -v mv)
  export REAL_MV WRITTEN_OVER=$1
  stub mv '
    "$REAL_MV" "$@"
    echo write >>"$WORK/writes"
    [ "$(wc -l <"$WORK/writes")" -gt "$WRITTEN_OVER" ] || echo "{\"numStartups\": 7}" >"$2"'
}

@test "a trust that Claude Code writes over is recorded again" {
  written_over 1

  may_serve trust_folder /a

  jq -e '.projects["/a"].hasTrustDialogAccepted and .numStartups == 7' "$CLAUDE_CONFIG_DIR/.claude.json"
}

@test "a trust that never holds is refused" {
  written_over 2

  run --separate-stderr may_serve trust_folder /a

  [ "$status" -eq 1 ]
  [[ $stderr == *"could not record"* ]]
}

@test "a trust it cannot record is refused, and the file stays as it was" {
  echo 'not JSON' >"$CLAUDE_CONFIG_DIR/.claude.json"

  run --separate-stderr may_serve trust_folder /a

  [ "$status" -eq 1 ]
  [[ $stderr == *"could not record"* ]]
  [ "$(<"$CLAUDE_CONFIG_DIR/.claude.json")" = "not JSON" ]
}
