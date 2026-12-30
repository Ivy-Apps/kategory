#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs, and a masked failure fails the assertion around it
# session.sh, spliced after trust.sh into a script named `launcher`, with tmux
# as a stub that records its calls and a fake systemd-run. relay.bats covers
# what claude-relay uses of it, e2e.sh with the real tmux.

load ../../../tools/shell-check/test_helper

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

  grep -qxF "tmux -L chief-t1 new-session -d -s chief-t1 -c $WORK -x 200 -y 50 env -u TMUX -u TMUX_PANE claude --flavor-flag --session-id $id --remote-control chief t1 /engineer build t1" "$CALLS" ||
    fail_showing "$CALLS" "the session did not start with its id"
}

# systemd-run as systemd 260 runs a scope: it refuses a unit name still
# loaded, names the unit itself when given none, and expands $TOKEN and $$ in
# the command unless told not to. Every scope here keeps a process, so its
# unit stays loaded.
fake_systemd_run() {
  export UNITS="$WORK/units"
  mkdir "$UNITS"
  stub systemd-run 'echo "systemd-run $*" >>"$CALLS"
unit=run-$$ expand=yes
while [ "$1" != -- ]; do
  case "$1" in
    --unit=*) unit=${1#--unit=} ;;
    --expand-environment=no) expand=no ;;
  esac
  shift
done
shift
mkdir "$UNITS/$unit" 2>/dev/null || {
  echo "Unit $unit.scope was already loaded" >&2
  exit 1
}
command=("$@")
if [ "$expand" = yes ]; then
  command=("${command[@]//"\${TOKEN}"/"${TOKEN-}"}")
  command=("${command[@]//"\$\$"/"\$"}")
fi
exec "${command[@]}"'
}

@test "start_session under systemd starts its tmux server in a scope of its own" {
  fake_systemd_run

  launcher start_session "$WORK" chief-t1 linux-systemd "chief t1" "/engineer build t1"

  grep -qE "^systemd-run --user --scope .* -- tmux -L chief-t1 new-session " "$CALLS" ||
    fail_showing "$CALLS" "tmux did not start in the scope"
}

@test "start_session under systemd passes a prompt that names variables as it is" {
  fake_systemd_run
  local prompt='/engineer mask ${TOKEN}, it costs $$5'

  TOKEN=dummy-value launcher start_session "$WORK" chief-t1 linux-systemd "chief t1" "$prompt"

  grep -qxF "tmux -L chief-t1 new-session -d -s chief-t1 -c $WORK -x 200 -y 50 env -u TMUX -u TMUX_PANE claude --flavor-flag --remote-control chief t1 $prompt" "$CALLS" ||
    fail_showing "$CALLS" "the prompt changed on the way"
}

@test "start_session under systemd starts again under a tmux name whose last scope still holds a process" {
  fake_systemd_run
  launcher start_session "$WORK" chief-run1 linux-systemd "chief run1" "/engineer resume run1"

  run launcher start_session "$WORK" chief-run1 linux-systemd "chief run1" "/engineer resume run1"

  [ "$status" -eq 0 ] || fail "exit $status: $output"
  [ "$(grep -c '^tmux -L chief-run1 new-session ' "$CALLS")" -eq 2 ] || fail_showing "$CALLS" "no second session"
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
