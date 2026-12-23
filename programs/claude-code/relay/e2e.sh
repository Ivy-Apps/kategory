# shellcheck shell=bash
# claude-relay end to end, with the real kernel and tmux: a run handed over in
# the bridge worktree its lead was launched in, a predecessor that exits 0 on SIGINT as
# Claude Code does, and a fake Claude Code as the successor. Called with the
# relay to test; `state` ($STATE overrides it), `state-hook`, git, tmux and
# jq on PATH.
set -euo pipefail
relay=$1
STATE=${STATE:-state}

root=$PWD
export HOME=$PWD/home XDG_STATE_HOME=$PWD/state CLAUDE_CONFIG_DIR=$PWD/config TMUX_TMPDIR=$PWD/tmux
export GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@t GIT_COMMITTER_NAME=t GIT_COMMITTER_EMAIL=t@t
mkdir -p "$HOME" "$XDG_STATE_HOME" "$CLAUDE_CONFIG_DIR" "$TMUX_TMPDIR"
fail() {
  echo "relay e2e: $*" >&2
  exit 1
}

# Given: a repository the user trusted once, and an engineer's run in a
# worktree a Remote Control server made there, its notes dir named as the
# engineer skill names it, started by a lead launched in the repository.
git init -q repo
git -C repo commit -q --allow-empty -m init
git -C repo remote add origin https://github.com/some-org/some-app.git
git -C repo worktree add -q --detach .claude/worktrees/bridge-cse_e
main=$(cd repo && pwd -P)
work=$main/.claude/worktrees/bridge-cse_e
jq -n --arg main "$main" '{projects: {($main): {hasTrustDialogAccepted: true}}}' >"$CLAUDE_CONFIG_DIR/.claude.json"
cd "$work"
printed=$("$STATE" init --notes "$root/engineer-some-org-some-app-relay-title")
run=$(sed -n 's/^run \([^ ]*\).*/\1/p' <<<"$printed" | head -1)
[ -n "$run" ] || fail "state init named no run"
# bind_payload <session> <launch dir> <run dir> <printed>: the hook payload of
# <session>'s `state init` in <run dir>, which printed <printed>, run by a
# session launched in <launch dir>: it binds the session to the run.
bind_payload() {
  jq -n --arg session "$1" --arg launched "$2" --arg work "$3" --arg printed "$4" --arg transcript "$root/$1.jsonl" \
    '{session: $session, cwd: $launched, agent: null, lead_role: null, harness: "claude-code", transcript_path: $transcript,
      launch_dir: $launched, event: "afterTool", tool: "shell", call: null,
      input: {command: "cd \($work) && state init", description: "start the run"},
      output: {stdout: "\($printed)\n", stderr: "", interrupted: false}, context: null}'
}
bind_payload s1 "$main" "$work" "$printed" | (cd "$main" && state-hook bind) >/dev/null
# The successor, the fake Claude Code, binds with this.
started=$root/successor
mkdir -p "$started"
bind_payload s2 "$main" "$work" "$printed" >"$started/bind.json"
"$STATE" record instructed goal "build it" >/dev/null
"$STATE" handover --reason user --summary "where it stands" --next "go on" >/dev/null

# Given: the predecessor, ended by SIGINT with exit 0, started in plan mode,
# and session variables that must not reach the successor.
# session_started <repository> <worktree>: sets `session` to the pid of a
# session that exits 0 on SIGINT, as Claude Code does, and whose <worktree> of
# <repository> goes with it, as the Remote Control server that made it removes
# it. Job control, so the background session does not ignore SIGINT.
session_started() {
  local repo=$1 bridge=$2
  set -m
  (
    trap 'kill "$sleeper"; git -C "$repo" worktree remove --force "$bridge"; exit 0' INT
    sleep 600 &
    sleeper=$!
    wait "$sleeper"
  ) &
  session=$!
  set +m
}
# predecessors_ended <count>: waits up to 30 s for $run's log to tell <count>
# predecessor_ended. By the run's id, as its worktree may be gone.
predecessors_ended() {
  local _ logged ended
  for _ in $(seq 1 30); do
    logged=$("$STATE" dump "$run")
    ended=$(jq -s 'map(select(.type == "predecessor_ended")) | length' <<<"$logged")
    [ "$ended" -ge "$1" ] && return
    sleep 1
  done
  fail "no predecessor_ended $1 in the run's log: $logged"
}
session_started "$main" "$work"
predecessor=$session
export CLAUDE_CODE_CHILD_SESSION=1 CLAUDECODE=1 STATE_SESSION=s1 CLAUDE_CODE_RETRY_WATCHDOG=1
export CLAUDE_RELAY_PERMISSION_MODE=plan

# When: the lead runs the launcher as `state next` names it.
out=$(CLAUDE_PID=$predecessor "$relay" "$run" 1 "/engineer resume $run")
echo "$out"
launched=$("$STATE" show)
# And: the predecessor's turn ends, as claude-wake arms at its Stop. Its end
# removes the worktree, so nothing below runs there.
"$STATE" wake arm >/dev/null
cd "$root"

# Then: the successor started in the repository, where the lead was
# launched, with the prompt, the predecessor's permission mode, a clean
# session environment and the watchdog; the repository is trusted; the
# predecessor ended, its worktree is gone, and the run's log tells both. The
# session's name holds a middle dot, written as bytes, as the linter cannot
# print it.
dot=$'\xc2\xb7'
predecessors_ended 1
[ ! -e "$work" ] || fail "the predecessor's worktree still stands"
grep -q "successor launched: restart 1, session relay-title $dot restart 1, tmux claude-relay-$run-1, linux" <<<"$launched" ||
  fail "no successor_launched in the run's log"
! kill -0 "$predecessor" 2>/dev/null || fail "the predecessor still runs"
# ended_on_time <tmux name>: the end, as the relay's log for <tmux name>
# tells it, waited for the successor's bind and the predecessor's idle: no
# wait timed out into the fallback, and it sent SIGINT.
ended_on_time() {
  local log=$XDG_STATE_HOME/claude-relay/$1.log
  grep -q 'SIGINT' "$log" || fail "the end step logged no SIGINT: $(<"$log")"
  ! grep -q 'state relay await' "$log" || fail "a wait fell back: $(<"$log")"
}
ended_on_time "claude-relay-$run-1"
cwd=$(<"$started/cwd")
args=$(<"$started/args")
[ "$cwd" = "$main" ] || fail "the successor started in $cwd"
[[ $args == "--permission-mode plan --remote-control relay-title $dot restart 1 /engineer resume $run" ]] ||
  fail "the successor got: $args"
! grep -qE '^(CLAUDE_CODE_CHILD_SESSION|CLAUDECODE|STATE_SESSION|CLAUDE_PID)=' "$started/env" ||
  fail "a session variable reached the successor"
grep -qx 'CLAUDE_CODE_RETRY_WATCHDOG=1' "$started/env" || fail "the watchdog did not carry over"
grep -qx 'CLAUDE_RELAY_PERMISSION_MODE=plan' "$started/env" || fail "the next relay would lose the permission mode"
grep -qx 'CLAUDE_CODE_DISABLE_NOTIFICATION_PRESENCE_CHECK=1' "$started/env" || fail "pushes stay held"
jq -e --arg main "$main" '.projects[$main].hasTrustDialogAccepted and .remoteDialogSeen and .hasSeenAutoModeOutsideReadPrompt' \
  "$CLAUDE_CONFIG_DIR/.claude.json" >/dev/null || fail "the repository is not trusted"
tmux -L "claude-relay-$run-1" kill-server

# Given: the phone's path. A 10x run whose run dir is its own
# repository, under ~/.10x, started by a lead that a Remote Control server
# launched in its own bridge-* worktree of a trusted repository, with an
# origin to fetch main from.
unset STATE_SESSION
git init -q --bare origin.git
git init -q -b main phone
git -C phone commit -q --allow-empty -m init
git -C phone remote add origin "$root/origin.git"
git -C phone push -q origin main
phone=$(cd phone && pwd -P)
git -C "$phone" worktree add -q --detach .claude/worktrees/bridge-cse_x
bridge=$phone/.claude/worktrees/bridge-cse_x
jq --arg phone "$phone" '.projects[$phone].hasTrustDialogAccepted = true' "$CLAUDE_CONFIG_DIR/.claude.json" >trusted.json
mv trusted.json "$CLAUDE_CONFIG_DIR/.claude.json"
run_dir=$HOME/.10x/phone-2026-12-17
git init -q "$run_dir"
git -C "$run_dir" commit -q --allow-empty -m init
run_dir=$(cd "$run_dir" && pwd -P)
cd "$run_dir"
initialized=$("$STATE" init --notes "$run_dir" --flow 10x)
run=$(sed -n 's/^run \([^ ]*\).*/\1/p' <<<"$initialized" | head -1)
[ -n "$run" ] || fail "state init named no run"
bind_payload p0 "$bridge" "$run_dir" "$initialized" | (cd "$bridge" && state-hook bind) >/dev/null
# Each successor starts in the relay's own worktree of the repository, and
# the fake Claude Code records and binds beside it.
relay_dir=$phone/.claude/worktrees/relay-$run
started=$phone/.claude/worktrees/successor
mkdir -p "$started"
bind_payload p1 "$relay_dir" "$run_dir" "$initialized" >"$started/bind.json"
"$STATE" record instructed goal "build it" >/dev/null
export AGENT_RELAY=$relay
# relayed <session> <pid> <cwd>: <session>, which runs as <pid> in <cwd>,
# hands the run over and runs the RUN line its handover printed there, as
# the lead's Bash tool does from wherever its shell stands.
relayed() {
  local line
  line=$(STATE_SESSION=$1 "$STATE" handover --reviewed --reason context --summary "where it stands" --next "go on" | tail -1)
  [[ $line == "RUN cd $run_dir && "* ]] || fail "the handover's RUN line does not cd to the run dir: $line"
  (cd "$3" && STATE_SESSION=$1 CLAUDE_PID=$2 bash -c "${line#RUN }")
  # The session's turn ends, as claude-wake arms at its Stop.
  STATE_SESSION=$1 "$STATE" wake arm >/dev/null
}
session_started "$phone" "$bridge"

# When: gen0 relays from its bridge worktree.
relayed p0 "$session" "$bridge"

# Then: gen1 started in the relay's own worktree, gen0 ended on time.
predecessors_ended 1
ended_on_time "claude-relay-$run-1"
! kill -0 "$session" 2>/dev/null || fail "gen0 still runs"
[[ $(<"$started/args") == *"--remote-control phone $dot restart 1 $dot 2026-12-17 "* ]] || fail "gen1 got: $(<"$started/args")"
[ "$(<"$started/cwd")" = "$relay_dir" ] || fail "gen1 started in $(<"$started/cwd"), not $relay_dir"

# When: gen0's bridge worktree is gone, and gen1, its pid the tmux pane's,
# relays from its own dir.
[ ! -e "$bridge" ] || fail "gen0's worktree still stands"
bind_payload p2 "$relay_dir" "$run_dir" "$initialized" >"$started/bind.json"
rm "$started/cwd"
gen1=$(tmux -L "claude-relay-$run-1" display-message -p -t "claude-relay-$run-1" '#{pane_pid}')
relayed p1 "$gen1" "$relay_dir"

# Then: gen2 started in the same worktree, and gen1 ended on time.
predecessors_ended 2
ended_on_time "claude-relay-$run-2"
! kill -0 "$gen1" 2>/dev/null || fail "gen1 still runs"
[[ $(<"$started/args") == *"--remote-control phone $dot restart 2 $dot 2026-12-17 "* ]] || fail "gen2 got: $(<"$started/args")"
[ "$(<"$started/cwd")" = "$relay_dir" ] || fail "gen2 started in $(<"$started/cwd"), not $relay_dir"

# And: the same restart again is refused, and nothing more starts.
if CLAUDE_PID=$gen1 "$relay" "$run" 2 "/10x-engineer resume"; then
  fail "a second relay of one handover started"
fi
tmux -L "claude-relay-$run-2" kill-server
