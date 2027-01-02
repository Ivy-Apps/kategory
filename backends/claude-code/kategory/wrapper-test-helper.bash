# shellcheck shell=bash
# The world and the assembled script that link.bats and remote-control.bats
# share. A suite loads tools/shell-check/test_helper first.
#
# default.nix splices in these values. If a name here stops matching it, the
# assembled script fails its own shellcheck phase.

# A fresh home and the values of the wrapper, in $WORK.
wrapper_world() {
  export WORK="$BATS_TEST_TMPDIR"
  export HOME="$WORK/home"
  mkdir -p "$HOME"
  # The terminal the suite runs in may be a HERDR tab.
  unset HERDR_PANE_ID HC_TERMINAL_ID AGENT_RELAY

  # The relocated files, read-only as in the store.
  export store_dir="$WORK/store"
  local files="$store_dir/files"
  mkdir -p "$files/skills/engineer" "$files/agents"
  echo skill >"$files/skills/engineer/SKILL.md"
  echo role >"$files/agents/checker.md"
  echo instructions >"$files/CLAUDE.md"
  echo '{"hooks":{}}' >"$files/settings.json"
  chmod 444 "$files/skills/engineer/SKILL.md" "$files/agents/checker.md" "$files/CLAUDE.md" "$files/settings.json"

  export claude_bin=claude runtime_path="$WORK/runtime" config_dir=.claude-kategory
  export skills_dir="$files/skills" agents_dir="$files/agents"
  export instructions_file="$files/CLAUDE.md" settings_file="$files/settings.json"
  declare -gA secret_files=()
  # Set by claude-kategory-rc only: its keep_awake and no_prompt, its loop
  # and its own fragments.
  declare -ga keep_awake=() no_prompt=() serve_loop=() before_load=()
}

# The whole wrapper, in the order default.nix splices its fragments.
launch() {
  local fragment
  {
    declare -p secret_files keep_awake no_prompt serve_loop
    for fragment in permission-mode.sh relay-host.sh ../link/replace.sh link.sh \
      "${before_load[@]}" ../load/load.sh; do
      echo "source '$BATS_TEST_DIRNAME/$fragment'"
    done
  } >"$WORK/wrapper"
  bash -euo pipefail "$WORK/wrapper" "$@"
}
