#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2030,SC2031,SC2154,SC2312 # a fake's body expands when it runs, each test is its own subshell, lead-test-helper names the lead, and a masked failure fails the assertion around it
# antigravity-relay, assembled as default.nix splices it. The old session is a
# real process. Fakes are `state`, which knows one run by its worktree, tmux,
# which holds one session and runs its program at once, the launcher, `agy`,
# `systemctl` and `sleep`.

load ../../../tools/shell-check/test_helper
load lead-test-helper

prompt="/engineer resume run1"
name=antigravity-relay-run1-3

setup() {
  WORK=$(cd "$BATS_TEST_TMPDIR" && pwd -P)
  export WORK XDG_STATE_HOME="$WORK/state home" idle_exit=0 at="" do=""
  log=$XDG_STATE_HOME/antigravity-relay/$name.log
  # Names tmux would expand or end a command at.
  export worktree="$WORK/run's #{pid} tree;" successor="$WORK/new #(one);"
  unset TMUX TMUX_PANE KATEGORY_WAKE
  mkdir -p "$worktree" "$successor" "${log%/*}"
  reachable_lead
  cd "$worktree" || return
  end_seconds=200

  # At the event $at, a poll by its number or the idle wait, it runs $do.
  stub state '[ "$PWD" = "$worktree" ] || exit 2
case "$*" in
  "relay successor --tmux-session antigravity-relay-run1-3 --platform "*)
    echo "$6" >"$WORK/platform"
    [ ! -e "$WORK/refuses" ] || { echo "no handover to relay" >&2; exit 2; }
    echo "session name: a title"
    [ -e "$WORK/names-no-dir" ] || echo "successor dir: $successor" ;;
  "relay await bound --seconds "*)
    if [ "$5" != 0 ]; then
      echo poll >>"$WORK/polls"
      [ "$(grep -c . "$WORK/polls")" != "$at" ] || eval "$do"
    fi
    [ ! -e "$WORK/broken" ] || { echo "not a state store" >&2; exit 2; }
    [ -e "$WORK/bound" ] ;;
  "relay await idle --seconds 8")
    [ "$at" != idle ] || eval "$do"
    exit "$idle_exit" ;;
  "relay ended run1") echo ended >>"$WORK/ended" ;;
  *) exit 2 ;;
esac'
  stub tmux '[ "$1 $2" = "-L antigravity-relay-run1-3" ] || exit 1
shift 2
case "$*" in
  "new-session -d -s antigravity-relay-run1-3 -x 200 -y 50 "*)
    [ ! -e "$WORK/open" ] || { echo "duplicate session" >&2; exit 1; }
    touch "$WORK/open"
    shift 8
    program=()
    while [ "$1" != ";" ]; do program+=("$1"); shift; done
    [ "$2 $3 $4" = "run-shell -b -c" ] || exit 1
    printf %s "${5/%\\;/;}" >"$WORK/end-dir"
    printf %s "$6" >"$WORK/end-command"
    env -0 >"$WORK/server-env"
    TMUX=this TMUX_PANE=%0 "${program[@]}" ;;
  "has-session -t antigravity-relay-run1-3") [ -e "$WORK/open" ] ;;
  "kill-session -t antigravity-relay-run1-3")
    rm "${WORK:?}/open" || exit
    # The server ends with its last session, and sends this to the end step.
    kill -TERM "$PPID" ;;
  *) exit 1 ;;
esac'
  stub launcher 'pwd -P >"$WORK/started-in"
printf "%s\n" "$@" >"$WORK/started-with"
env -0 >"$WORK/started-env"'
  stub systemctl 'exit 1'
  real_sleep=$(type -P sleep)
  stub sleep "echo \"\$1\" >>\"\$WORK/slept\"
exec '$real_sleep' 0.05"
}

teardown() {
  [[ -z ${old-} ]] || kill -KILL "$old" 2>/dev/null || true
}

# The program, its settings as default.nix's toShellVars writes them.
install_relay() {
  {
    printf '#!%s\nset -euo pipefail\n' "$BASH"
    echo "bind_seconds=20 idle_seconds=8 end_seconds=$end_seconds"
    printf 'source %q\n' "$BATS_TEST_DIRNAME/message.sh" "$BATS_TEST_DIRNAME/relay.sh"
    echo 'main "$@"'
  } >"$WORK/bin/antigravity-relay"
  chmod +x "$WORK/bin/antigravity-relay"
}

# The relay as a shell command of the lead's agent, which env.sh lets through.
relay() {
  install_relay
  ANTIGRAVITY_CONVERSATION_ID=$lead ANTIGRAVITY_ROOT_CONVERSATION_ID=$lead ANTIGRAVITY_CSRF_TOKEN=token \
    KATEGORY_LAUNCH_ID=$launch KATEGORY_LAUNCHER="$WORK/bin/launcher" KATEGORY_LAUNCHER_PID=${old-1} \
    TMUX=outer TMUX_PANE=%9 BASH_ENV="$BATS_TEST_DIRNAME/../hooks/env.sh" \
    "$BASH" -c '"$@"' agent antigravity-relay run1 3 "$prompt"
}

end_step() {
  install_relay
  run antigravity-relay end "$name" run1 "$old" "$launch" "$lead" "$prompt"
}

# The end step a relay started, with the folder, command and variables tmux got.
end_step_of_tmux() {
  mapfile -d "" -t given <"$WORK/server-env"
  cd "$(cat "$WORK/end-dir")" || return
  run env -i "${given[@]}" sh -c "$(cat "$WORK/end-command")"
}

# Sets `old` to a process that ends on SIGINT, as agy and its supervisor do.
old_session() {
  # Job control: else a process in the background ignores SIGINT.
  set -m
  "$real_sleep" 600 3>&- &
  old=$!
  set +m
}

# One that ignores the signals $*.
stubborn_session() {
  # Set before the fork, so it never lives without.
  trap '' "$@"
  "$real_sleep" 600 3>&- &
  old=$!
  trap - "$@"
}

old_session_gone() {
  "$real_sleep" 0 &
  old=$!
  wait "$old"
}

runs() { kill -0 "$old" 2>/dev/null; }

assert_new_one_left() {
  [ "$status" -eq 0 ] || fail_showing "$log" "exit $status: $output"
  ! runs || fail_showing "$log" "the old session still runs"
  [ -e "$WORK/open" ] || fail_showing "$log" "the new session is gone"
  [ "$(cat "$WORK/ended")" = ended ] || fail "the run's log does not tell the end once"
  [ ! -e "$WORK/inbox" ] || fail "a message was sent: $(cat "$WORK/inbox")"
}

assert_old_one_left() {
  [ "$status" -eq 0 ] || fail_showing "$log" "exit $status: $output"
  runs || fail_showing "$log" "the old session is gone"
  [ ! -e "$WORK/open" ] || fail_showing "$log" "the new session is still open"
  [ ! -e "$WORK/ended" ] || fail "the run's log tells an end"
  [[ $(cat "$WORK/inbox") == "$lead: "*"resume in a fresh one with: $prompt"* ]] || fail "no resume line"
}

# ---- relay --------------------------------------------------------------------

@test "starts the same launcher with the prompt, in the folder the kernel names" {
  run relay

  [ "$status" -eq 0 ] || fail "exit $status: $output"
  [ "$(cat "$WORK/started-in")" = "$successor" ]
  [ "$(cat "$WORK/started-with")" = "-i
$prompt" ]
  [[ $output == *"tmux -L $name attach"*"$prompt"* ]] || fail "$output"
}

@test "the new session gets the user's variables and none that name the old one" {
  KATEGORY_WAKE=off GEMINI_API_KEY=key run relay

  [ "$status" -eq 0 ] || fail "exit $status: $output"
  tr '\0' '\n' <"$WORK/started-env" >"$WORK/lines"
  grep -qx KATEGORY_WAKE=off "$WORK/lines"
  grep -qx GEMINI_API_KEY=key "$WORK/lines"
  ! grep -E '^(ANTIGRAVITY_|STATE_SESSION|KATEGORY_LAUNCH_ID|BASH_ENV|TMUX)' "$WORK/lines" || fail "it got them"
}

@test "the end step it leaves with tmux ends the old session" {
  old_session
  run relay
  [ "$status" -eq 0 ] || fail "exit $status: $output"
  touch "$WORK/bound"

  end_step_of_tmux

  assert_new_one_left
}

@test "the end step it leaves with tmux tells the lead when it closed the new session" {
  old_session
  run relay
  [ "$status" -eq 0 ] || fail "exit $status: $output"

  end_step_of_tmux

  assert_old_one_left
}

@test "under systemd the new session's tmux gets a scope of its own" {
  stub uname 'echo Linux'
  stub systemctl '[ "$*" = "--user show-environment" ]'
  stub systemd-run '[[ " $* " == *" --user --scope "* ]] || exit 1
touch "$WORK/scoped"
while [ "$1" != -- ]; do shift; done
shift
exec "$@"'

  run relay

  [ "$status" -eq 0 ] || fail "exit $status: $output"
  [ "$(cat "$WORK/platform")" = linux-systemd ]
  [ -e "$WORK/scoped" ]
  [ "$(cat "$WORK/started-in")" = "$successor" ]
}

@test "when the kernel refuses nothing starts, and its reason is shown" {
  touch "$WORK/refuses"

  run relay

  [ "$status" -eq 2 ]
  [ "$output" = "no handover to relay" ]
  [ ! -e "$WORK/open" ]
}

@test "a repeated call says the new session already starts, and asks the kernel for no other" {
  touch "$WORK/open"

  run relay

  [ "$status" -eq 0 ] || fail "exit $status: $output"
  [[ $output == *"already starts"*"tmux -L $name attach"*"End your turn now"* ]] || fail "$output"
  [ ! -e "$WORK/platform" ] || fail "the kernel was asked"
  [ ! -e "$WORK/started-in" ] || fail "a session started"
}

# After the kernel's yes, which it gives once per handover, only the user can.
assert_resumes_by_hand() {
  run relay
  [ "$status" -ne 0 ] || fail "exit 0: $output"
  [[ $output == *"fix: end this session and resume in a fresh one with: $prompt" ]] || fail "$output"
  [ ! -e "$WORK/started-in" ] || fail "a session started"
}

@test "with no folder named it fails with the line to resume by hand" {
  touch "$WORK/names-no-dir"
  assert_resumes_by_hand
}

@test "with the folder gone it fails with the line to resume by hand" {
  successor=$WORK/none
  assert_resumes_by_hand
}

@test "another agent's program that inherited AGENT_RELAY replaces no session" {
  install_relay
  export KATEGORY_LAUNCH_ID=$launch KATEGORY_LAUNCHER="$WORK/bin/launcher" KATEGORY_LAUNCHER_PID=1

  ANTIGRAVITY_ROOT_CONVERSATION_ID=$lead STATE_SESSION=another run antigravity-relay run1 3 "$prompt"
  [ "$status" -eq 2 ]
  run env -u ANTIGRAVITY_ROOT_CONVERSATION_ID -u STATE_SESSION antigravity-relay run1 3 "$prompt"
  [ "$status" -eq 2 ]

  [ ! -e "$WORK/platform" ] || fail "the kernel was asked"
  [ ! -e "$WORK/open" ] || fail "a session started"
}

# ---- the end step: exactly one session is left --------------------------------

@test "bound, the new one open, the old one runs: the new one is left" {
  touch "$WORK/bound" "$WORK/open"
  old_session
  end_step
  assert_new_one_left
}

@test "bound, the new one closed, the old one runs: the old one is left" {
  touch "$WORK/bound"
  old_session
  end_step
  assert_old_one_left
}

@test "not bound, the new one open, the old one runs: the old one is left" {
  touch "$WORK/open"
  old_session
  end_step
  assert_old_one_left
  [ ! -e "$WORK/slept" ] || fail "it slept on top of the checks' own wait"
}

@test "not bound, the new one closed, the old one runs: the old one is left" {
  old_session
  end_step
  assert_old_one_left
}

@test "bound, the new one open, the old one gone: the new one is left" {
  touch "$WORK/bound" "$WORK/open"
  old_session_gone
  end_step
  assert_new_one_left
}

@test "not bound, the new one open, the old one gone: the new one is left, with no more polls" {
  touch "$WORK/open"
  old_session_gone
  end_step
  assert_new_one_left
  [ "$(grep -c . "$WORK/polls")" -eq 1 ]
}

# ---- the end step: what changes while it waits --------------------------------

@test "a new session that takes its time is waited for" {
  old_session
  touch "$WORK/open"

  at=3 do='touch "$WORK/bound"' end_step

  assert_new_one_left
}

@test "the wait ends as soon as the new session died" {
  old_session
  touch "$WORK/open"

  at=2 do='rm "${WORK:?}/open"' end_step

  assert_old_one_left
  [ "$(grep -c . "$WORK/polls")" -eq 2 ]
}

@test "a check that fails at once does not cut the wait short" {
  old_session
  touch "$WORK/open" "$WORK/broken"

  end_step

  assert_old_one_left
  [ "$(paste -sd , "$WORK/slept")" = 5,5,5,5 ]
}

@test "a new session that bound the run stays, though a later check fails" {
  old_session
  touch "$WORK/open" "$WORK/bound"

  at=idle do='touch "$WORK/broken"' end_step

  assert_new_one_left
}

@test "a new session that bound the run just before it would be closed stays" {
  old_session
  touch "$WORK/open"

  at=idle do='touch "$WORK/bound"' end_step

  assert_new_one_left
}

@test "a new session that bound the run and died since leaves the old one" {
  old_session
  touch "$WORK/open" "$WORK/bound"

  at=idle do='rm "${WORK:?}/open"' end_step

  assert_old_one_left
}

@test "an old session that ends during the last wait leaves the new one, though it is not bound" {
  old_session
  export old
  touch "$WORK/open"

  at=idle do='kill -KILL "$old"; while kill -0 "$old" 2>/dev/null; do sleep 1; done' end_step

  assert_new_one_left
}

# ---- the end step: how the old session ends -----------------------------------

@test "the old session's turn may end first, and one that does not is ended all the same" {
  old_session
  export old
  touch "$WORK/open" "$WORK/bound"

  idle_exit=1 at=idle do='! kill -0 "$old" || touch "$WORK/ran-on"' end_step

  [ -e "$WORK/ran-on" ] || fail "it was ended in its turn"
  assert_new_one_left
}

@test "an old session that ignores SIGINT gets SIGTERM" {
  stubborn_session INT
  touch "$WORK/open" "$WORK/bound"

  end_seconds=10 end_step

  assert_new_one_left
}

@test "the end of an old session that ignores both is not told to the run's log" {
  stubborn_session INT TERM
  touch "$WORK/open" "$WORK/bound"

  end_seconds=3 end_step

  [ "$status" -eq 1 ]
  [ ! -e "$WORK/ended" ]
  grep -qF "$old still runs" "$log"
}

@test "a lead told of the failed relay has no saved address, so no wake" {
  old_session

  end_step

  assert_old_one_left
  [ ! -e "$address" ] || fail "the address is still there"
}

@test "a lead that cannot be told is in the log, and can still be woken" {
  old_session
  printf %s another >"$store/launches/$lead"

  end_step

  [ "$status" -eq 0 ]
  runs
  grep -qF "the lead could not be told" "$log"
  [ -e "$address" ]
}
