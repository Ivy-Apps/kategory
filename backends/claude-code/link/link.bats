#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs, and a masked failure fails the assertion around it
# lib.nix splices in these values and apply_skills. If a name here stops matching
# it, the assembled script fails its own shellcheck phase.

load ../../../tools/shell-check/test_helper

setup() {
  export WORK="$BATS_TEST_TMPDIR"
  export HOME="$WORK/home"
  mkdir -p "$HOME"

  # Read-only, as in the store.
  echo instructions >"$WORK/instructions"
  echo '{"model":"opus"}' >"$WORK/settings"
  echo '{"coda":{"url":"https://example.com"}}' >"$WORK/mcp.json"
  chmod 444 "$WORK/instructions" "$WORK/settings" "$WORK/mcp.json"

  export instructions_file="$WORK/instructions" settings_file="$WORK/settings"
  export mcp_static_file="$WORK/mcp.json"
  script_on_path keyed-json-update "$BATS_TEST_DIRNAME/../../../tools/keyed-json/update.sh"
}

teardown() { stop_background; }

link() {
  {
    echo 'apply_skills() { touch "$WORK/skills-applied"; }'
    echo "source '$BATS_TEST_DIRNAME/replace.sh'"
    echo "source '$BATS_TEST_DIRNAME/link.sh'"
  } >"$WORK/flavor"
  bash -euo pipefail "$WORK/flavor"
}

@test "applies the skills" {
  link

  [ -e "$WORK/skills-applied" ]
}

@test "the instructions and settings replace what is there" {
  mkdir "$HOME/.claude"
  echo "by hand" >"$HOME/.claude/CLAUDE.md"
  echo "by hand" >"$HOME/.claude/settings.json"

  link

  [ "$(cat "$HOME/.claude/CLAUDE.md")" = instructions ]
  [ "$(cat "$HOME/.claude/settings.json")" = '{"model":"opus"}' ]
}

@test "a reader never sees half of the settings" {
  mkdir "$HOME/.claude"
  echo old >"$HOME/.claude/settings.json"
  settings_file="$WORK/settings-fifo"
  mkfifo "$settings_file"
  in_background link

  write_half "$settings_file" '{"model":' "$HOME/.claude"
  [ "$(cat "$HOME/.claude/settings.json")" = old ]

  finish_write '"sonnet"}'
  [ "$(cat "$HOME/.claude/settings.json")" = '{"model":"sonnet"}' ]
}

@test "a reader never sees half of the instructions" {
  mkdir "$HOME/.claude"
  echo old >"$HOME/.claude/CLAUDE.md"
  instructions_file="$WORK/instructions-fifo"
  mkfifo "$instructions_file"
  in_background link

  write_half "$instructions_file" 'first half, ' "$HOME/.claude"
  [ "$(cat "$HOME/.claude/CLAUDE.md")" = old ]

  finish_write 'second half'
  [ "$(cat "$HOME/.claude/CLAUDE.md")" = 'first half, second half' ]
}

@test "the instructions and settings are private to the user" {
  link

  [ "$(stat -c %a "$HOME/.claude/CLAUDE.md")" = 600 ]
  [ "$(stat -c %a "$HOME/.claude/settings.json")" = 600 ]
}

@test "a second link rewrites files that came from the read-only store" {
  link

  run link

  [ "$status" -eq 0 ]
}

@test "the MCP servers are replaced and the rest of ~/.claude.json stays" {
  echo '{"projects":{"a":1},"mcpServers":{"old":{}}}' >"$HOME/.claude.json"

  link

  [ "$(jq -cS . "$HOME/.claude.json")" = '{"mcpServers":{"coda":{"url":"https://example.com"}},"projects":{"a":1}}' ]
}

@test "a first link creates ~/.claude.json" {
  link

  [ "$(jq -c . "$HOME/.claude.json")" = '{"mcpServers":{"coda":{"url":"https://example.com"}}}' ]
}

@test "an unreadable ~/.claude.json stops the link, untouched and with no temp file" {
  echo 'not json' >"$HOME/.claude.json"

  run --separate-stderr link

  [ "$status" -ne 0 ]
  [ "$(cat "$HOME/.claude.json")" = "not json" ]
  [ "$(find "$HOME" -maxdepth 1 -name '.claude.json.*' | wc -l)" -eq 0 ]
}
