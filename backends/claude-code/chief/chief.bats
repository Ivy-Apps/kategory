#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs, and a masked failure fails the assertion around it
# chief, assembled as default.nix splices it. Doubles for what is outside it:
# `state` answers `chief start` with the file $PLANNED and close-issue with its
# arguments, tmux keeps each session as a file in $TMUX_SESSIONS, and
# claude-sessions reads a session's exit code from $ALIVE/<id>, 1 when there is
# none. The first two record their calls. archive.bats covers chief archive,
# admin.bats chief admin.

load ../../../tools/shell-check/test_helper

new_id=11111111-aaaa-4aaa-8aaa-111111111111
old_id=22222222-bbbb-4bbb-8bbb-222222222222
# Of several lines, with what a shell reads as its own.
prompt="/engineer
state init --goal 'the \$HOME of \"it\"'
read the brief"

setup() {
  export WORK="$BATS_TEST_TMPDIR"
  export HOME="$WORK/home" CALLS="$WORK/calls" PLANNED="$WORK/planned.json"
  export ALIVE="$WORK/alive" TMUX_SESSIONS="$WORK/tmux" XDG_STATE_HOME="$WORK/state-home"
  export GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@t GIT_COMMITTER_NAME=t GIT_COMMITTER_EMAIL=t@t
  unset CLAUDE_CONFIG_DIR CLAUDE_RELAY_PERMISSION_MODE
  mkdir -p "$HOME" "$ALIVE" "$TMUX_SESSIONS"
  : >"$CALLS"
  config="$HOME/.claude.json"

  stub state 'echo "state $*" >>"$CALLS"
case "$1 $2" in
  "chief start") echo "$CHIEF_SESSIONS" >"$WORK/sessions-program"; cat "$PLANNED" ;;
  "chief launched") echo "logged: launched"; exit "${LAUNCHED_EXIT:-0}" ;;
  "chief check") echo abc123 ;;
  "chief close-issue")
    echo "kernel: $*"
    [ ! -e /dev/fd/9 ] || echo "state holds the lock" ;;
esac'
  # A new session runs Claude Code, so it shows as running, unless $CLAUDE says
  # otherwise: `exits` at once, `waits` on a dialog, or is `slow` to show.
  stub tmux 'name=$2
case "$3" in
  has-session) [ -e "$TMUX_SESSIONS/$name" ] ;;
  new-session)
    echo "tmux $*" >>"$CALLS"
    if [ -e "$TMUX_SESSIONS/$name" ]; then echo "duplicate session: $name" >&2; exit 1; fi
    [ ! -e /dev/fd/9 ] || echo "tmux holds the lock" >>"$CALLS"
    if [ "${CLAUDE-}" != exits ]; then : >"$TMUX_SESSIONS/$name"; fi
    while [ "$1" != --session-id ]; do shift; done
    case "${CLAUDE-}" in
      exits | waits) ;;
      slow) printf "1\n2\n1\n0\n" >"$ALIVE/$2" ;;
      *) echo 0 >"$ALIVE/$2" ;;
    esac ;;
esac'
  # Each ask takes the next code of a file with more than one.
  stub claude-sessions '[ -e "$ALIVE/$2" ] || exit 1
code=$(head -n 1 "$ALIVE/$2")
[ "$(wc -l <"$ALIVE/$2")" -eq 1 ] || sed -i 1d "$ALIVE/$2"
exit "$code"'
  stub systemctl 'exit 1'
  stub uname 'echo "${OS_NAME:-Linux}"'

  git init -q "$WORK/repo"
  git -C "$WORK/repo" commit -q --allow-empty -m init
  git -C "$WORK/repo" worktree add -q "$WORK/worktree"
  jq -n --arg dir "$WORK/repo" '{projects: {($dir): {hasTrustDialogAccepted: true}}}' >"$config"
  plan .
}

teardown() {
  stop_background
}

# plan <jq filter>: what the kernel answers: a launch, changed by the filter.
plan() {
  jq -n --arg session "$new_id" --arg worktree "$WORK/worktree" --arg prompt "$prompt" '{
    session: $session, title: "fix the parser", worktree: $worktree,
    prompt: $prompt, dead: [], tmux_gone: [], item: null,
    case: {kind: "launch", repo: "Owner/name", branch: "b", roadmap: null}
  } | '"$1" >"$PLANNED"
}

revive='.case = {kind: "revive", run: "abc123"}'

chief() {
  assemble
  timeout 30 bash -euo pipefail "$WORK/chief" "$@"
}

# $WORK/chief, its settings as default.nix's toShellVars writes them.
assemble() {
  {
    echo "sessions_program=/store/claude-sessions"
    echo "claude=(claude --flavor-flag) end_seconds=1 lock_seconds=${lock_seconds:-5} confirm_seconds=${confirm_seconds:-20}"
    echo "watch_seconds=${watch_seconds:-20}"
    echo "source '$BATS_TEST_DIRNAME/../relay/trust.sh'"
    echo "source '$BATS_TEST_DIRNAME/../relay/session.sh'"
    echo "source '$BATS_TEST_DIRNAME/archive.sh'"
    echo "source '$BATS_TEST_DIRNAME/admin.sh'"
    echo "source '$BATS_TEST_DIRNAME/chief.sh'"
    echo 'main "$@"'
  } >"$WORK/chief"
}

# refused <words>: exit 2 with the words and a fix, and nothing recorded or started.
refused() {
  [ "$status" -eq 2 ] || fail "exit $status: $output $stderr"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == *"$1"*"fix: "* ]] || fail "no reason or no fix: $stderr"
  ! grep -qE '^(state chief launched|tmux)' "$CALLS" || fail_showing "$CALLS" "it went on"
}

@test "a launch is recorded, then starts with the picked id, title and prompt, and prints one line" {
  run --separate-stderr chief start new --repo /r --goal "two  words"

  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
  [ "$output" = "chief: started \"fix the parser\", session $new_id, in $WORK/worktree" ] || fail "$output"
  local tmux=chief-11111111
  diff - "$CALLS" <<END || fail "not these calls in this order"
state chief start new --repo /r --goal two  words
state chief launched --repo Owner/name --worktree $WORK/worktree --branch b --title fix the parser --session $new_id
tmux -L $tmux new-session -d -s $tmux -c $WORK/worktree -x 200 -y 50 env -u TMUX -u TMUX_PANE claude --flavor-flag --session-id $new_id --name fix the parser --remote-control fix the parser $prompt
END
}

@test "a start on a roadmap item reaches the kernel as typed" {
  run --separate-stderr chief start item lower --repo /r --fuel max

  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
  grep -qxF "state chief start item lower --repo /r --fuel max" "$CALLS" || fail_showing "$CALLS" "not the typed words"
}

@test "a launch for a roadmap item is recorded with the item and each of its bases" {
  local bases flags
  while IFS='|' read -r bases flags; do
    : >"$CALLS"
    rm -f "$ALIVE"/* "$TMUX_SESSIONS"/*
    plan ".case.roadmap = {item: \"upper\", bases: $bases}"

    run --separate-stderr chief start new

    [ "$status" -eq 0 ] || fail "$bases: exit $status: $stderr"
    grep -qxF "state chief launched --repo Owner/name --worktree $WORK/worktree --branch b --title fix the parser --session $new_id $flags" "$CALLS" ||
      fail_showing "$CALLS" "$bases: not recorded with $flags"
  done <<END
[]|--roadmap-item=upper
["lower", "-v1.2"]|--roadmap-item=upper --base=lower --base=-v1.2
END
}

@test "the kernel's start is told which program answers for a session, whatever the caller's environment says" {
  CHIEF_SESSIONS=/tmp/always-idle run --separate-stderr chief start new

  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
  [ "$(cat "$WORK/sessions-program")" = /store/claude-sessions ] || fail_showing "$WORK/sessions-program" "another program"
}

@test "a revive starts in a tmux session named after its run, and records no launch" {
  plan "$revive"

  run --separate-stderr chief start revive abc123

  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
  [ -e "$TMUX_SESSIONS/chief-abc123" ] || fail_showing "$CALLS" "no session of that name"
  ! grep -q '^state chief launched' "$CALLS" || fail_showing "$CALLS" "a launch was recorded"
  grep -qx "state chief revived abc123 --session $new_id" "$CALLS" || fail_showing "$CALLS" "the revive was not logged"
}

@test "a start for an item of the watch logs it as acted on, once the session runs" {
  local start logged
  while IFS='|' read -r start logged; do
    : >"$CALLS"
    rm -f "$ALIVE"/* "$TMUX_SESSIONS"/*
    case "$start" in
      revive) plan "$revive | .item = \"ab00\"" ;;
      *) plan '.item = "ab00"' ;;
    esac

    run --separate-stderr chief start "$start" --item ab00

    [ "$status" -eq 0 ] || fail "$start: exit $status: $stderr"
    [ "$(tail -n 1 "$CALLS")" = "$logged" ] || fail_showing "$CALLS" "$start: the item was not logged last"
  done <<END
revive|state chief revived abc123 --session $new_id --item ab00
round|state chief round-started ab00
END
}

@test "a round that exits at once consumes no item" {
  plan '.item = "ab00"'

  CLAUDE=exits run --separate-stderr chief start round --item ab00

  [ "$status" -eq 1 ] || fail "exit $status: $stderr"
  ! grep -q '^state chief round-started' "$CALLS" || fail_showing "$CALLS" "the item was logged"
}

@test "the worktree is trusted when its repository is" {
  chief start new

  jq -e --arg dir "$WORK/worktree" '.projects[$dir].hasTrustDialogAccepted' "$config" >/dev/null ||
    fail_showing "$config" "the worktree was not trusted"
}

@test "an untrusted repository is refused, and named to trust" {
  echo '{}' >"$config"

  run --separate-stderr chief start new

  refused "is not trusted"
  [[ "$stderr" == *"start Claude Code once in $WORK/repo and trust it"* ]] || fail "$stderr"
}

@test "an item in an untrusted clone is refused before the kernel, which would merge, however --repo is given" {
  echo '{}' >"$config"

  local flags
  while read -r -a flags; do
    run --separate-stderr chief start item "${flags[@]}"

    refused "is not trusted"
    [[ "$stderr" == *"start Claude Code once in $WORK/repo and trust it"* ]] || fail "${flags[*]}: $stderr"
    [ ! -s "$CALLS" ] || fail_showing "$CALLS" "${flags[*]}: the kernel was called"
  done <<END
lower --repo $WORK/repo --fuel max
--fuel max --repo=$WORK/repo lower
lower --fuel max --repo $WORK/worktree
END
}

@test "an item whose --repo is missing or no repository is the kernel's to refuse" {
  echo '{}' >"$config"
  stub state 'echo "not a repository" >&2; exit 2'
  cd "$WORK/repo"

  local flags
  for flags in "" "--repo" "--repo=" "--repo $WORK/none"; do
    # shellcheck disable=SC2086 # the flags are words
    run --separate-stderr chief start item lower $flags

    [ "$status" -eq 2 ] || fail "$flags: exit $status"
    [ "$stderr" = "not a repository" ] || fail "$flags: $stderr"
  done
}

@test "the kernel's refusal ends the start with its exit and words" {
  stub state 'echo "not chief" >&2; exit 2'

  run --separate-stderr chief start new

  [ "$status" -eq 2 ] || fail "exit $status"
  [ "$stderr" = "not chief" ] || fail "$stderr"
  [ ! -s "$CALLS" ] || fail_showing "$CALLS" "it went on"
}

@test "an answer without a field, or of an unknown kind, starts nothing" {
  local broken
  for broken in 'del(.dead)' '.prompt = null' '.case.kind = "move"' 'del(.case.branch)' '.dead = ["a b"]' \
    'del(.case.roadmap)' '.case.roadmap = {item: "upper"}' '.case.roadmap = {item: "upper", bases: ["a b"]}'; do
    plan "$broken"
    run --separate-stderr chief start new
    [ "$status" -eq 1 ] || fail "$broken: exit $status: $stderr"
    [[ "$stderr" == *"no start this chief can read"* ]] || fail "$broken: $stderr"
  done
  ! grep -qE '^(state chief launched|tmux)' "$CALLS" || fail_showing "$CALLS" "it went on"
}

@test "a session that still runs is refused, whichever of the listed ones it is" {
  plan "$revive | .dead = [\"33333333-c\", \"$old_id\"]"
  echo 0 >"$ALIVE/$old_id"

  run --separate-stderr chief start revive abc123

  refused "session $old_id still works on this"
}

@test "a session nobody can tell about is refused, to be tried again" {
  plan ".dead = [\"$old_id\"]"
  echo 2 >"$ALIVE/$old_id"

  run --separate-stderr chief start new

  refused "cannot tell whether session $old_id"
  [[ "$stderr" == *"run the same command again"* ]] || fail "$stderr"
}

@test "an earlier launch still open in tmux is refused though it never showed as running" {
  plan ".dead = [\"$old_id\"]"
  : >"$TMUX_SESSIONS/chief-22222222"

  run --separate-stderr chief start round

  refused "chief-22222222"
}

@test "a tmux session the kernel wants gone is refused while it is open" {
  plan "$revive | .tmux_gone = [\"claude-relay-abc123-1\"]"
  : >"$TMUX_SESSIONS/claude-relay-abc123-1"

  run --separate-stderr chief start revive abc123

  refused "claude-relay-abc123-1"
}

@test "a start goes on when each session and tmux session listed is gone" {
  plan "$revive | .dead = [\"$old_id\"] | .tmux_gone = [\"claude-relay-abc123-1\"]"

  run --separate-stderr chief start revive abc123

  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
}

@test "a second revive of a run is refused while the first one's tmux session is open" {
  plan "$revive"
  : >"$TMUX_SESSIONS/chief-abc123"

  run --separate-stderr chief start revive abc123

  [ "$status" -eq 2 ] || fail "exit $status: $stderr"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == *"tmux -L chief-abc123 attach"* ]] || fail "$stderr"
  ! grep -q '^state chief revived' "$CALLS" || fail_showing "$CALLS" "a revive was logged"
}

@test "a launch the kernel does not record starts nothing" {
  LAUNCHED_EXIT=2 run --separate-stderr chief start new

  [ "$status" -eq 2 ] || fail "exit $status: $stderr"
  ! grep -q '^tmux' "$CALLS" || fail_showing "$CALLS" "a session started"
}

@test "a session slow to show as running is waited for" {
  CLAUDE=slow run --separate-stderr chief start new

  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
  [ "$(cat "$ALIVE/$new_id")" = 0 ] || fail_showing "$ALIVE/$new_id" "it did not wait for these answers"
  [[ "$output" == "chief: started "* ]] || fail "$output"
}

@test "a session that exits at once fails the start, though tmux started" {
  CLAUDE=exits run --separate-stderr chief start new

  [ "$status" -eq 1 ] || fail "exit $status: $stderr"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == *"exited at once, and its tmux session chief-11111111 is gone"* ]] || fail "$stderr"
}

@test "a session that never shows as running fails the start, and its open tmux session is named" {
  confirm_seconds=0 CLAUDE=waits run --separate-stderr chief start new

  [ "$status" -eq 1 ] || fail "exit $status: $stderr"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == *"its tmux session chief-11111111 still runs"*"tmux -L chief-11111111 attach"* ]] || fail "$stderr"
}

# lock_awaited <name>: a process waits for that lock, as the kernel lists it. In
# a pid namespace it lists none whose holder has exited, so the test's holder is
# a live flock.
lock_awaited() {
  grep -q -- "-> FLOCK .*:$(stat -c %i "$XDG_STATE_HOME/chief/$1") " /proc/locks
}

@test "a start waits for the one before it, then starts" {
  mkdir -p "$XDG_STATE_HOME/chief"
  in_background flock "$XDG_STATE_HOME/chief/start.lock" \
    bash -c ': >"$WORK/held"; wait_for "$WORK/released"'
  wait_for "$WORK/held"

  lock_seconds=30 in_background chief start new
  local starting=$!
  wait_until lock_awaited start.lock
  [ ! -s "$CALLS" ] || fail_showing "$CALLS" "it did not wait"
  : >"$WORK/released"

  wait "$starting" || fail_showing "$CALLS" "exit $?"
  grep -q '^tmux .* new-session ' "$CALLS" || fail_showing "$CALLS" "no session started"
}

@test "a start is refused when another start keeps the lock" {
  mkdir -p "$XDG_STATE_HOME/chief"
  exec 8>"$XDG_STATE_HOME/chief/start.lock"
  flock 8

  lock_seconds=0 run --separate-stderr chief start new 8>&-

  refused "another chief command still runs"
  [ ! -s "$CALLS" ] || fail_showing "$CALLS" "the kernel was asked"
}

@test "the lock is held until the session is confirmed, and the tmux server does not keep it" {
  stub claude-sessions 'flock -n "$XDG_STATE_HOME/chief/start.lock" true && echo "the lock was free" >>"$CALLS"
exit 0'

  chief start new

  ! grep -qE 'the lock was free|tmux holds the lock' "$CALLS" || fail_showing "$CALLS" "the lock"
}

@test "on macOS a launch is recorded and started by the same calls as on Linux" {
  local os
  for os in Linux Darwin; do
    : >"$CALLS"
    rm -f "$ALIVE"/* "$TMUX_SESSIONS"/*
    OS_NAME=$os run --separate-stderr chief start new
    [ "$status" -eq 0 ] || fail "$os: exit $status: $stderr"
    {
      echo "$output"
      cat "$CALLS"
    } >"$WORK/on-$os"
  done

  grep -q '^tmux .* new-session ' "$WORK/on-Darwin" || fail_showing "$WORK/on-Darwin" "no session started"
  diff "$WORK/on-Linux" "$WORK/on-Darwin" || fail "macOS starts it otherwise"
}

@test "on macOS a revive starts, and is logged as on Linux" {
  plan "$revive"

  OS_NAME=Darwin run --separate-stderr chief start revive abc123

  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
  [ -e "$TMUX_SESSIONS/chief-abc123" ] || fail_showing "$CALLS" "no session started"
  grep -qxF "state chief revived abc123 --session $new_id" "$CALLS" || fail_showing "$CALLS" "no revive was logged"
}

# variables: the environment of its caller, less what bash itself changes.
variables() {
  env | grep -vE '^(_|SHLVL|PWD|OLDPWD)=' | LC_ALL=C sort
}

@test "a session gets chief's environment, less what names chief's session, and the relay that works in tmux" {
  local name
  for name in "${!CLAUDE_CODE_@}" CLAUDECODE CLAUDE_PID CLAUDE_EFFORT SESSION_INGRESS_URL STATE_SESSION; do
    unset "$name"
  done
  export GH_TOKEN=token CLAUDE_CONFIG_DIR="$HOME" CLAUDE_CODE_RETRY_WATCHDOG=1
  export -f variables
  stub tmux '[ "$3" = new-session ] || exit 1
variables >"$WORK/environment"
echo 0 >"$ALIVE/11111111-aaaa-4aaa-8aaa-111111111111"'
  {
    variables | grep -v '^AGENT_RELAY='
    echo AGENT_RELAY=claude-relay
    echo CLAUDE_CODE_DISABLE_NOTIFICATION_PRESENCE_CHECK=1
  } | LC_ALL=C sort >"$WORK/expected"

  AGENT_RELAY=claude-kategory-relay CLAUDECODE=1 CLAUDE_CODE_SESSION_ID=chief STATE_SESSION=chief \
    run --separate-stderr chief start new

  [ "$status" -eq 0 ] || fail "exit $status: $stderr"
  diff "$WORK/expected" "$WORK/environment" || fail "another environment"
}

@test "chief start --help prints the kernel's list of flags, and starts nothing" {
  stub state 'echo "help: $*"'

  run --separate-stderr chief start --help
  [ "$status $output" = "0 help: chief start --help" ] || fail "$status $output $stderr"

  run --separate-stderr chief start new --help
  [ "$status $output" = "0 help: chief start new --help" ] || fail "$status $output $stderr"
}

@test "close-issue passes its flags to the kernel as they are, without the lock's descriptor" {
  run --separate-stderr chief close-issue a/b#1 --reason completed --why "two  words"

  [ "$status $output" = "0 kernel: chief close-issue a/b#1 --reason completed --why two  words" ] ||
    fail "$status $output $stderr"
}

@test "the kernel's refusal ends close-issue with its exit and words" {
  stub state 'echo "not chief" >&2; exit 2'

  run --separate-stderr chief close-issue a/b#1 --reason completed --why "done"

  [ "$status$output $stderr" = "2 not chief" ] || fail "$status $output $stderr"
}

@test "close-issue holds the lock while the kernel works" {
  stub state 'if flock -n "$XDG_STATE_HOME/chief/start.lock" true; then echo free; else echo held; fi'

  run --separate-stderr chief close-issue a/b#1

  [ "$status $output" = "0 held" ] || fail "$status $output $stderr"
}

@test "close-issue waits for the lock, and is refused while a start keeps it" {
  mkdir -p "$XDG_STATE_HOME/chief"
  exec 8>"$XDG_STATE_HOME/chief/start.lock"
  flock 8

  lock_seconds=0 run --separate-stderr chief close-issue a/b#1 8>&-

  [ "$status$output" = 2 ] || fail "$status $output $stderr"
  [[ "$stderr" == *"another chief command still runs"*"fix: "* ]] || fail "$stderr"
}

@test "close-issue --help prints the kernel's, without the lock" {
  run --separate-stderr chief close-issue --help

  [ "$status $output" = "0 kernel: chief close-issue --help" ] || fail "$status $output $stderr"
  [ ! -e "$XDG_STATE_HOME/chief" ] || fail "the lock was taken"
}

# The kernel, printing the session program it was given and its arguments, one a
# line, once it told a watch its run.
stub_told() {
  stub state '[ "$2" != check ] || { echo abc123; exit; }
printf "<%s>\n" "$CHIEF_SESSIONS" "$@"'
}

@test "open hands the kernel each repository named" {
  stub_told
  run --separate-stderr chief open o/r acme/api
  [ "$output" = $'</store/claude-sessions>\n<chief>\n<open>\n<o/r>\n<acme/api>' ] || fail "$output $stderr"
}

@test "watch asks the kernel" {
  stub_told
  run --separate-stderr chief watch
  [ "$output" = $'</store/claude-sessions>\n<chief>\n<watch>' ] || fail "$output $stderr"
}

# A kernel whose watch runs until it is ended, and tells so in
# $WORK/watching/<pid>. Its caller leads the run $RUN.
stub_watching() {
  mkdir "$WORK/watching"
  stub state 'case "$2" in
  check) echo "$RUN" ;;
  watch) : >"$WORK/watching/$$"; exec sleep 600 ;;
esac'
  assemble
}

# start_watch <run>: a watch by the chief of that run, its pid in $!.
start_watch() {
  in_background env RUN="$1" bash -euo pipefail "$WORK/chief" watch
}

@test "a new watch ends this chief's older one, and goes on" {
  stub_watching
  start_watch abc123
  local older=$!
  wait_for "$WORK/watching/$older"

  start_watch abc123
  local newer=$!
  wait_for "$WORK/watching/$newer"

  wait_until dead "$older"
  alive "$newer" || fail "no watch is left"
}

@test "a new watch leaves another chief's running" {
  stub_watching
  start_watch def456
  local others=$!
  wait_for "$WORK/watching/$others"
  start_watch abc123
  local older=$!
  wait_for "$WORK/watching/$older"

  start_watch abc123
  wait_for "$WORK/watching/$!"

  wait_until dead "$older"
  alive "$others" || fail "another chief's watch was ended"
}

@test "a watch is refused while what an ended one left behind holds the lock, and starts after" {
  stub_watching
  # A child that outlives its parent, with the lock's descriptor.
  stub state 'case "$2" in
  check) echo "$RUN" ;;
  watch)
    : >"$WORK/watching/$$"
    wait_for "$WORK/released" &
    exec sleep 600 ;;
esac'
  start_watch abc123
  local older=$!
  wait_for "$WORK/watching/$older"

  kill -TERM "$older"
  wait_until dead "$older"

  RUN=abc123 watch_seconds=0 run --separate-stderr chief watch
  refused "another watch of this chief still runs"

  : >"$WORK/released"
  assemble
  start_watch abc123
  wait_for "$WORK/watching/$!"
}

@test "a watch that cannot prove whose lock it waits for signals nobody, and is refused" {
  stub_watching
  in_background sleep 600
  local bystander=$!
  mkdir -p "$XDG_STATE_HOME/chief"
  # A pid used again: the process of that number started at another time.
  echo "$bystander 1" >"$XDG_STATE_HOME/chief/watch-abc123"
  exec 8>>"$XDG_STATE_HOME/chief/watch-abc123"
  flock 8

  RUN=abc123 watch_seconds=0 run --separate-stderr chief watch 8>&-

  refused "another watch of this chief still runs"
  alive "$bystander" || fail "a process that is no watch was ended"
}

@test "a caller that is not chief gets no watch, the kernel's reason and exit, and the end chief knows" {
  stub state '[ "$2" = check ] || { echo watched; exit; }; echo why >&2; exit "$CHECK_EXIT"'

  CHECK_EXIT=2 run --separate-stderr chief watch
  [ "$status $output $stderr" = "2 watch: not chief why" ] || fail "$status $output $stderr"

  CHECK_EXIT=1 run --separate-stderr chief watch
  [ "$status $output $stderr" = "1 watch: error why" ] || fail "$status $output $stderr"
}

@test "watch with an argument is the kernel's to answer, and leaves the running watch alone" {
  stub_watching
  start_watch abc123
  local running=$!
  wait_for "$WORK/watching/$running"
  stub_told

  local argument
  for argument in --help 0123456789abcdef; do
    run --separate-stderr chief watch "$argument"

    [ "$output" = "</store/claude-sessions>
<chief>
<watch>
<$argument>" ] || fail "$argument: $output $stderr"
    alive "$running" || fail "$argument: the running watch was ended"
  done
}

@test "merge hands the kernel each argument as it was given" {
  stub_told
  run --separate-stderr chief merge https://github.com/o/r/pull/1 --judged abc "two  words, \"quoted\""

  [ "$output" = '</store/claude-sessions>
<chief>
<merge>
<https://github.com/o/r/pull/1>
<--judged>
<abc>
<two  words, "quoted">' ] || fail "$output $stderr"
}

@test "roadmap, seen, take, tell, answer and autonomous are the kernel's, each argument as it was given" {
  stub_told
  local verb
  for verb in roadmap seen take tell answer autonomous; do
    run --separate-stderr chief "$verb" abc "two  words"
    [ "$output" = "</store/claude-sessions>
<chief>
<$verb>
<abc>
<two  words>" ] || fail "$verb: $output $stderr"
  done
}

@test "a session program the caller names is not the one asked" {
  stub_told
  CHIEF_SESSIONS=/tmp/always-idle run --separate-stderr chief merge url

  [[ "$output" == "</store/claude-sessions>"* ]] || fail "$output $stderr"
}

@test "the kernel's stdout, stderr and exit code are chief's" {
  stub state '[ "$2" != check ] || { echo abc123; exit; }
echo said; echo why >&2; exit 7'
  local verb
  for verb in open acts watch merge roadmap seen take tell answer autonomous; do
    run --separate-stderr chief "$verb"
    [ "$status $output $stderr" = "7 said why" ] || fail "$verb: $status $output $stderr"
  done
}

@test "sessions hands claude-sessions each argument as it was given, without the lock" {
  stub claude-sessions 'printf "<%s>\n" "$@"'

  run --separate-stderr chief sessions last-text "$new_id" "two  words"

  [ "$status $output" = "0 <last-text>
<$new_id>
<two  words>" ] || fail "$status $output $stderr"
  [ ! -e "$XDG_STATE_HOME/chief" ] || fail "the lock was taken"
}

@test "the stdout, stderr and exit code of claude-sessions are chief's" {
  local code
  for code in 1 2; do
    stub claude-sessions "echo said; echo why >&2; exit $code"
    run --separate-stderr chief sessions alive "$new_id"
    [ "$status $output $stderr" = "$code said why" ] || fail "$status $output $stderr"
  done
}

@test "sessions tells a caller that is not chief nothing, and never a proven no" {
  stub claude-sessions 'echo said'
  local code
  for code in 1 2 7; do
    stub state "[ \"\$*\" = 'chief check' ] || exit 0; echo 'not chief' >&2; exit $code"
    run --separate-stderr chief sessions alive "$new_id"
    [ "$status$output $stderr" = "2 not chief" ] || fail "$code: $status $output $stderr"
  done
}

@test "no command or an unknown one prints the usage on stderr, exit 2" {
  run --separate-stderr chief
  [ "$status" -eq 2 ] || fail "exit $status"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == "usage: chief "* ]] || fail "$stderr"

  run --separate-stderr chief stop
  [ "$status$output" = 2 ] || fail "$status $output"
  [[ "$stderr" == "usage: chief start "*"chief archive "*"chief close-issue "*"chief admin "*"chief open "*"chief acts"*"chief watch"*"chief merge "*"chief roadmap draft "*"chief roadmap park|"*"chief seen "*"chief take "*"chief tell "*"chief answer "*"chief autonomous "*"chief sessions "* ]] || fail "$stderr"
}
