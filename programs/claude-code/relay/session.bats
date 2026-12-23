#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs, and a masked failure fails the assertion around it
# session.sh, spliced after trust.sh into a script named `launcher`, with tmux
# and systemd-run as stubs that record their calls. relay.bats covers what
# claude-relay uses of it, e2e.sh with the real tmux.

load ../../shell-check/test_helper

setup() {
  export WORK="$BATS_TEST_TMPDIR"
  export HOME="$WORK/home" CALLS="$WORK/calls"
  export GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@t GIT_COMMITTER_NAME=t GIT_COMMITTER_EMAIL=t@t
  unset CLAUDE_CONFIG_DIR CLAUDE_RELAY_PERMISSION_MODE
  mkdir -p "$HOME"
  : >"$CALLS"
  config="$HOME/.claude.json"
  stub tmux 'echo "tmux $*" >>"$CALLS"'
}

# A process a test failed to end would outlive the suite.
teardown() {
  [ -z "${process-}" ] || kill -KILL "$process" 2>/dev/null || true
}

# launcher <function> <argument...>: calls it as a script that shares session.sh does.
launcher() {
  {
    echo "claude=(claude --flavor-flag) end_seconds=${end_seconds:-1}"
    echo "source '$BATS_TEST_DIRNAME/trust.sh'"
    echo "source '$BATS_TEST_DIRNAME/session.sh'"
    echo '"$@"'
  } >"$WORK/launcher"
  timeout 30 bash -euo pipefail "$WORK/launcher" "$@"
}

# A repository at $WORK/repo, and its worktree at $WORK/worktree.
repo_with_worktree() {
  git init -q "$WORK/repo"
  git -C "$WORK/repo" commit -q --allow-empty -m init
  git -C "$WORK/repo" worktree add -q "$WORK/worktree"
}

@test "start_session passes a session id to Claude Code before --remote-control" {
  local id=00000000-0000-4000-8000-000000000001

  launcher start_session "$WORK" chief-t1 linux "chief t1" "/engineer build t1" --session-id "$id"

  grep -qxF "tmux -L chief-t1 new-session -d -s chief-t1 -c $WORK -x 200 -y 50 claude --flavor-flag --session-id $id --remote-control chief t1 /engineer build t1" "$CALLS" ||
    fail_showing "$CALLS" "the session did not start with its id"
}

@test "start_session under systemd starts its tmux server in a scope of its own" {
  stub systemd-run 'echo "systemd-run $*" >>"$CALLS"'

  launcher start_session "$WORK" chief-t1 linux-systemd "chief t1" "/engineer build t1"

  grep -qF "systemd-run --user --scope --collect --quiet --unit=chief-t1 -- tmux -L chief-t1 new-session " "$CALLS" ||
    fail_showing "$CALLS" "tmux did not start in the scope"
}

@test "trust_worktree trusts a worktree whose main checkout is trusted" {
  repo_with_worktree
  launcher trust "$WORK/repo"

  launcher trust_worktree "$WORK/worktree" "$(launcher main_checkout "$WORK/worktree")"

  jq -e --arg dir "$WORK/worktree" '.projects[$dir].hasTrustDialogAccepted' "$config" >/dev/null ||
    fail_showing "$config" "the worktree was not trusted"
}

@test "trust_worktree refuses a worktree whose main checkout nobody trusted" {
  repo_with_worktree
  echo '{}' >"$config"

  run launcher trust_worktree "$WORK/worktree" "$(launcher main_checkout "$WORK/worktree")"

  [ "$status" -eq 1 ] || fail "exit $status: $output"
  [ "$(cat "$config")" = '{}' ] || fail_showing "$config" ".claude.json changed"
}

@test "end_process ends a process, and its log line names the script and the signal" {
  # Job control, so the background process does not ignore SIGINT.
  set -m
  sleep 600 3>&- &
  process=$!
  set +m

  # Time for a loaded runner to deliver SIGINT, under launcher's 30 s guard.
  end_seconds=10 run launcher end_process "$process"

  [ "$status" -eq 0 ] || fail "exit $status: $output"
  [[ "$output" == *" launcher: SIGINT to $process" ]] || fail "$output"
  ! kill -0 "$process" 2>/dev/null || fail "the process still runs"
}

@test "end_process returns 1 and leaves a process that ignores both signals running" {
  bash -c 'trap "" INT TERM; : >"$WORK/ignoring"; exec sleep 600' 3>&- &
  process=$!
  wait_for "$WORK/ignoring"

  run launcher end_process "$process"

  [ "$status" -eq 1 ] || fail "exit $status: $output"
  [[ "$output" == *"SIGINT to $process"*"SIGTERM to $process"*"launcher: $process still runs"* ]] || fail "$output"
  kill -0 "$process" || fail "the process was killed"
}
