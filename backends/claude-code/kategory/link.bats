#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2119,SC2120,SC2154,SC2312 # wrapper-test-helper sets the world, a stub's body expands when the stub runs, not every launch passes arguments, and a masked failure fails the assertion around it

load ../../../tools/shell-check/test_helper
load wrapper-test-helper

setup() {
  wrapper_world

  stub claude 'echo "dir: $CLAUDE_CONFIG_DIR args: $*"'
  dir="$HOME/.claude-kategory"
}

# The config dir: every path, its mode and link target, and CLAUDE.md.
listing() {
  find "$dir" -printf '%p %m %l\n' | sort
  cat "$dir/CLAUDE.md"
}

@test "a fresh home gets the skills, roles and instructions in its own dir" {
  launch

  [ "$(cat "$dir/skills/engineer/SKILL.md")" = skill ]
  [ "$(cat "$dir/agents/checker.md")" = role ]
  [ "$(cat "$dir/CLAUDE.md")" = instructions ]
  [ "$(stat -c %a "$dir/CLAUDE.md")" = 600 ]
}

@test "never creates the user's own ~/.claude or ~/.claude.json" {
  launch

  [ ! -e "$HOME/.claude" ]
  [ ! -e "$HOME/.claude.json" ]
}

@test "starts claude in its dir with the harness settings before the user's arguments" {
  run launch mcp list

  [ "$status" -eq 0 ]
  [ "$output" = "dir: $dir args: --settings $settings_file mcp list" ]
}

@test "exports the permission mode it starts in for the relay" {
  stub claude 'echo "mode: $CLAUDE_RELAY_PERMISSION_MODE args: $*"'

  run launch --permission-mode plan

  [ "$status" -eq 0 ]
  [ "$output" = "mode: plan args: --settings $settings_file --permission-mode plan" ]
}

@test "names the relay for a session it starts in a HERDR tab" {
  stub claude 'echo "relay: $AGENT_RELAY"'
  export HERDR_PANE_ID=p_1

  run launch

  [ "$status" -eq 0 ]
  [ "$output" = "relay: claude-kategory-relay" ]
}

@test "a relaunch keeps what the user owns" {
  launch
  echo '{"model":"sonnet"}' >"$dir/settings.json"
  echo '{"mcpServers":{"x":{}}}' >"$dir/.claude.json"
  mkdir "$dir/skills/synced"
  echo mine >"$dir/agents/mine.md"
  ln -s "$WORK" "$dir/skills/linked-by-hand"

  launch

  [ "$(cat "$dir/settings.json")" = '{"model":"sonnet"}' ]
  [ "$(cat "$dir/.claude.json")" = '{"mcpServers":{"x":{}}}' ]
  [ -d "$dir/skills/synced" ]
  [ "$(cat "$dir/agents/mine.md")" = mine ]
  [ -L "$dir/skills/linked-by-hand" ]
}

@test "a relaunch restores the instructions edited by hand" {
  launch
  echo "by hand" >"$dir/CLAUDE.md"

  launch

  [ "$(cat "$dir/CLAUDE.md")" = instructions ]
}

@test "a skill gone from the store is unlinked" {
  mkdir -p "$dir/skills"
  ln -s "$store_dir/old-files/skills/retired" "$dir/skills/retired"

  launch

  [ ! -L "$dir/skills/retired" ]
  [ -L "$dir/skills/engineer" ]
}

@test "a second launch changes nothing" {
  launch
  local first
  first=$(listing)

  launch

  [ "$(listing)" = "$first" ]
}
