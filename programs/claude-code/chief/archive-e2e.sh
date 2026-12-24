# shellcheck shell=bash
# chief archive end to end, with the real kernel, git and claude-sessions, and
# a process that stands for the agent's session. close-issue is only refused
# here: what it does is on GitHub, and no test talks to it. Called with the
# chief to test and ../test-support/bind.sh; `state`, `state-hook`, run-id, git,
# faketime and jq on PATH. Linux only: it reads /proc.
set -euo pipefail
chief=$1
# shellcheck disable=SC1090 # an argument
source "$2"

root=$PWD
export HOME=$PWD/home XDG_STATE_HOME=$PWD/state CLAUDE_CONFIG_DIR=$PWD/config
export GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@t GIT_COMMITTER_NAME=t GIT_COMMITTER_EMAIL=t@t
mkdir -p "$HOME" "$XDG_STATE_HOME" "$CLAUDE_CONFIG_DIR/sessions"
fail() {
  echo "chief archive e2e: $*" >&2
  exit 1
}

chief_session=11111111-aaaa-4aaa-8aaa-111111111111
agent_session=22222222-bbbb-4bbb-8bbb-222222222222

# Given: a repository with an origin, chief's fleet run in it, and an agent's
# architect run in a worktree chief locked, its branch pushed.
git init -q --bare origin.git
git init -q -b main repo
main=$(cd repo && pwd -P)
work=$main/.claude/worktrees/agent
git -C "$main" commit -q --allow-empty -m init
git -C "$main" remote add origin "$root/origin.git"
git -C "$main" worktree add -q -b agent "$work"
git -C "$main" worktree lock --reason chief "$work"
git -C "$main" push -q origin main agent
# led_by <session> <dir> <flow> [<hours>]: sets `run` to a new run of <flow> in
# <dir>, which <session>, launched there, started that many hours ago and leads.
led_by() {
  local printed
  local -a ago=(faketime -f "-${4:-0}h")
  cd "$2"
  printed=$(STATE_SESSION=$1 "${ago[@]}" state init --flow "$3" --notes "$root/notes-$1")
  run=$(run-id <<<"$printed")
  [ -n "$run" ] || fail "state init named no run: $printed"
  bind_payload "$1" "$2" "$2" "$printed" | "${ago[@]}" state-hook bind >/dev/null
  cd "$root"
}
led_by "$chief_session" "$main" fleet
led_by "$agent_session" "$work" architect

# And: the agent's session, idle, as Claude Code registers it. Job control, so
# the background process does not ignore SIGINT.
set -m
sleep 600 &
process=$!
set +m
trap 'kill -KILL "$process" 2>/dev/null || true' EXIT
started=$(cut -d ' ' -f 22 "/proc/$process/stat")
jq -n --arg started "$started" --arg session "$agent_session" --arg cwd "$work" \
  '{procStart: $started, sessionId: $session, cwd: $cwd, status: "idle"}' >"$CLAUDE_CONFIG_DIR/sessions/$process.json"

# refused <session> <words> <chief argument...>: chief, called by <session>,
# exits 2 with <words>, and nothing was done.
refused() {
  local caller=$1 words=$2 said status=0 worktrees
  shift 2
  said=$(STATE_SESSION=$caller "$chief" "$@" 2>&1) || status=$?
  [ "$status" -eq 2 ] || fail "chief $1 exited $status: $said"
  [[ $said == *"$words"* ]] || fail "chief $1 did not say \"$words\": $said"
  kill -0 "$process" || fail "chief $1 ended the session, though refused"
  worktrees=$(git -C "$main" worktree list --porcelain)
  grep -qx 'locked chief' <<<"$worktrees" || fail "chief $1 unlocked the worktree, though refused"
}
# archived <words>: chief's archive of the run exits 0 and prints one line with
# <words>. The session is gone, its end logged once. The worktree is unlocked,
# and it, its branch and the run stand.
archived() {
  local said worktrees logged ends
  said=$(STATE_SESSION=$chief_session "$chief" archive "$run") || fail "chief archive failed: $said"
  [ "$said" = "archived $run: session $agent_session $1" ] || fail "chief archive printed: $said"
  ! kill -0 "$process" 2>/dev/null || fail "the session still runs"
  worktrees=$(git -C "$main" worktree list --porcelain)
  grep -qxF "worktree $work" <<<"$worktrees" || fail "the worktree is gone: $worktrees"
  ! grep -q '^locked' <<<"$worktrees" || fail "the worktree is still locked: $worktrees"
  [ -e "$work/.git" ] || fail "the worktree's directory is gone"
  git -C "$main" rev-parse -q --verify refs/heads/agent >/dev/null || fail "the branch is gone"
  logged=$(state dump "$run") || fail "the run is gone"
  ends=$(jq -s 'map(select(.type == "session_ended")) | length' <<<"$logged")
  [ "$ends" -eq 1 ] || fail "$ends session_ended in the run's log: $logged"
}

# When a session that is not chief calls either verb: refused.
refused "$agent_session" "session $agent_session" archive "$run"
refused "$agent_session" "session $agent_session" close-issue some-org/some-app#1 --reason completed --why "done"

# When the worktree holds work that is nowhere else: refused.
echo draft >"$work/draft"
refused "$chief_session" "worktree $work" archive "$run"
mv "$work/draft" "$root/draft"

# When the agent is in its turn: refused, until claude-wake arms at its Stop.
refused "$chief_session" "run $run is in its turn" archive "$run"
(cd "$work" && STATE_SESSION=$agent_session state wake arm >/dev/null)

# When chief runs under another Claude setup, which cannot see that the session
# lives: refused.
mkdir -p "$root/config-other/sessions"
CLAUDE_CONFIG_DIR=$root/config-other \
  refused "$chief_session" "session $agent_session belongs to another Claude setup" archive "$run"

# When nothing is open: archived, and again, the session gone already.
archived "ended"
archived "was already gone"

# Given: an architect's run quiet for 25 h in a locked worktree of its own, its
# session gone. The run archived above is unfinished too, but dead for less.
dead=$main/.claude/worktrees/dead
git -C "$main" worktree add -q -b dead "$dead"
git -C "$main" worktree lock --reason chief "$dead"
git -C "$main" push -q origin dead
led_by 33333333-cccc-4ccc-8ccc-333333333333 "$dead" architect 25

# swept <line...>: chief's sweep exits 0 and prints these lines. The dead run's
# worktree and branch stand, and nothing keeps the worktree locked.
swept() {
  local said expected worktrees
  expected=$(printf '%s\n' "$@")
  said=$(STATE_SESSION=$chief_session "$chief" archive --dead) || fail "chief archive --dead failed: $said"
  [ "$said" = "$expected" ] || fail "chief archive --dead printed: $said"
  [ -e "$dead/.git" ] || fail "the dead run's worktree is gone"
  git -C "$main" rev-parse -q --verify refs/heads/dead >/dev/null || fail "the dead run's branch is gone"
  worktrees=$(git -C "$main" worktree list --porcelain)
  ! grep -q '^locked' <<<"$worktrees" || fail "a worktree is still locked: $worktrees"
}

# When chief sweeps: the dead run is closed, and the second time nothing is.
swept "closed $run" "fix: to bring one back: chief start revive <run>"
closed=$(state dump "$run")
swept "no run to close, 1 dead for less than 24 h"
after=$(state dump "$run")
[ "$after" = "$closed" ] || fail "the second sweep wrote to the closed run"
