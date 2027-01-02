# shellcheck shell=bash disable=SC2154 # set by default.nix's toShellVars: the assembled script is checked whole
# antigravity-relay <run> <restart> <prompt>: starts the session that takes a run
# on after its lead's context handover. Then it leaves one session: the new one
# once it took the run over, else the old one. The lead runs it as `state next`
# says, in the run's worktree. From backends/claude-code/relay/{relay,session}.sh.
# That one ends the old session also when the new one never bound the run.
#
#   repeat  a call whose session already runs starts none and asks nothing
#   ask     `state relay successor`: the kernel's go, and the folder to start in
#   start   the same launcher there, in a tmux server of its own, under a
#           systemd user scope where there is one. That server also runs the end
#           step, as this script may end with the lead's session
#   end     waits until the new session bound the run, one of the two is gone or
#           $bind_seconds are over, then for the end of the old one's turn. Then
#           it ends one of the two. It logs to
#           $XDG_STATE_HOME/antigravity-relay/<tmux name>.log
#
# Its tmux socket and session are both antigravity-relay-<run>-<restart>: of two
# starts of one restart at once, the second fails on the duplicate session, and
# starts no end step.
#
# ../launch/launch.sh sets KATEGORY_LAUNCHER and KATEGORY_LAUNCHER_PID, the
# supervisor that ends with its agy. `state` and `agy` are on the PATH it set.

main() {
  case "${1-}" in
    end)
      shift
      end_step "$@"
      ;;
    *) relay "$@" ;;
  esac
}

relay() {
  if [[ $# -ne 3 ]]; then
    echo "usage: antigravity-relay <run> <restart> <prompt>" >&2
    exit 2
  fi
  local run=$1 restart=$2 prompt=$3 lead=${ANTIGRAVITY_ROOT_CONVERSATION_ID-}
  # Global, for the trap.
  by_hand=$(resume_by_hand "$prompt")
  # Another agent's program started from this session has its AGENT_RELAY too.
  if [[ -z $lead || ${STATE_SESSION-} != "$lead" ]]; then
    echo "antigravity-relay: this is not an Antigravity session's own shell, so there is no session to replace" >&2
    echo "fix: $by_hand" >&2
    exit 2
  fi
  : "${KATEGORY_LAUNCHER:?}" "${KATEGORY_LAUNCHER_PID:?}" "${KATEGORY_LAUNCH_ID:?}"
  local run_dir tmux_name="antigravity-relay-$run-$restart" platform log asked successor_dir end
  # Before the kernel: it would advise another handover, which can end in two
  # leads. Only this restart's session counts: an earlier one's can be the very
  # session that calls.
  # shellcheck disable=SC2310 # a predicate
  if tmux_runs "$tmux_name"; then
    tell_to_end_turn "the new session already starts" "$tmux_name"
    exit 0
  fi
  run_dir=$(pwd -P)
  platform=$(platform_of)
  log=$(log_file "$tmux_name")
  mkdir -p "${log%/*}"

  # It says what and why when it refuses.
  asked=$(state relay successor --tmux-session "$tmux_name" --platform "$platform") || exit
  trap '[[ $? -eq 0 ]] || printf "%s\n" "antigravity-relay: no new session was started" "fix: $by_hand" >&2' EXIT
  printf '%s\n' "$asked"
  successor_dir=$(sed -n 's/^successor dir: //p' <<<"$asked")
  : "${successor_dir:?state relay successor named no successor dir}"

  # All of it is ids, a store path and the kernel's prompt, so nothing tmux expands.
  end=$(printf '%q ' exec "$0" end "$tmux_name" "$run" "$KATEGORY_LAUNCHER_PID" "$KATEGORY_LAUNCH_ID" "$lead" "$prompt")
  start_session "$successor_dir" "$tmux_name" "$platform" "$prompt" "$run_dir" "$end"
  tell_to_end_turn "a new session starts" "$tmux_name"
}

# tell_to_end_turn <what happened> <tmux name>: what the lead does next.
tell_to_end_turn() {
  cat <<EOF
antigravity-relay: $1. To see it: tmux -L $2 attach
End your turn now. This session ends once the new one took the run over, which
can take $(((bind_seconds + 59) / 60)) minutes. Else the new one is closed and you get a message.
If neither happens, the user can $by_hand
EOF
}

# linux-systemd, linux or darwin, as a run's log records it. From session.sh.
platform_of() {
  local os
  os=$(uname -s)
  os=${os,,}
  if [[ $os == linux ]] && systemctl --user show-environment >/dev/null 2>&1; then
    echo linux-systemd
  else
    echo "$os"
  fi
}

# start_session <dir> <tmux name> <platform> <prompt> <run dir> <end command>: the
# new session, detached, in <dir>, and the end step in <run dir>, where `state`
# finds the run. One tmux command, so the one never starts without the other.
# Changed from session.sh.
start_session() (
  local dir=$1 tmux_name=$2 platform=$3 prompt=$4 run_dir=$5 end=$6
  local -a scope=()
  # A logout or the end of the old session's service does not end a scope's tmux.
  # No --expand-environment: it needs systemd 254. A scope expands nothing
  # without it, and the prompt holds no `$`.
  if [[ $platform == linux-systemd ]]; then
    scope=(systemd-run --user --scope --collect --quiet --description="$tmux_name" --)
  fi
  # What names the old session. The rest goes on, such as the API key,
  # KATEGORY_WAKE and KATEGORY_LEAD_MODEL.
  unset "${!ANTIGRAVITY_@}" STATE_SESSION KATEGORY_LAUNCH_ID
  # By cd, as tmux would expand a folder's name given to new-session's -c.
  # run-shell's -c is taken as it is, but for a last `;`, which ends a command.
  cd "$dir" || exit
  # Without TMUX: else a bare `tmux kill-server` of an agent ends its own session.
  exec "${scope[@]}" tmux -L "$tmux_name" \
    new-session -d -s "$tmux_name" -x 200 -y 50 \
    env -u TMUX -u TMUX_PANE "$KATEGORY_LAUNCHER" -i "$prompt" \; \
    run-shell -b -c "${run_dir/%;/\\;}" "$end"
)

# end_step <tmux name> <run> <old pid> <old launch> <old conversation> <prompt>:
# run once by the new session's tmux server. Exactly one session is left.
# shellcheck disable=SC2310 # predicates, and a message that may fail
end_step() {
  local tmux_name=$1 run=$2 pid=$3 launch=$4 conversation=$5 prompt=$6 log by_hand bound=no address
  # tmux sends it when its server ends, which is when the new session does.
  trap '' TERM
  by_hand=$(resume_by_hand "$prompt")
  log=$(log_file "$tmux_name")
  exec >>"$log" 2>&1

  if await_bound "$tmux_name" "$pid"; then
    bound=yes
  fi
  # A SIGINT in a turn would cut off what the lead says last.
  if running "$pid"; then
    state relay await idle --seconds "$idle_seconds" || say "so the end goes on"
  fi

  # A yes holds: a later check can fail while the new session is well. Without one
  # it is asked again, as the new session may have bound the run since.
  if { [[ $bound == yes ]] || state relay await bound --seconds 0; } && tmux_runs "$tmux_name"; then
    say "the new session took the run over"
    # Under errexit: with one that still runs, its end is not logged.
    end_process "$pid"
    state relay ended "$run"
  elif running "$pid"; then
    say "the new session did not take the run over: it is closed"
    tmux -L "$tmux_name" kill-session -t "$tmux_name" || say "it was gone already"
    if tell_lead "$launch" "$conversation" "The relay failed: the new session did not take run $run over, and it was closed. Only tell the user this, and that they can $by_hand
Do not run \`state next\`, and start no relay."; then
      # Else the wake tells it to run `state next` after all. Without the address
      # its sleeper ends. The lead's next shell command saves it again (env.sh).
      address=$(address_file "$launch")
      rm -f "$address"
    else
      say "the lead could not be told"
    fi
  else
    say "the old session is gone, so the new one stays"
    state relay ended "$run"
  fi
}

# await_bound <tmux name> <old pid>: until the new session bound the run, one of
# the two is gone, or bind_seconds are over. 1 when it did not see it bound.
# Counted in polls, so a machine that slept does not cut the wait short.
# shellcheck disable=SC2310 # predicates
await_bound() {
  local waited status answer=
  for ((waited = 0; waited < bind_seconds; waited += 5)); do
    status=0
    answer=$(state relay await bound --seconds 5 2>&1) || status=$?
    if [[ $status -eq 0 ]]; then
      say "$answer"
      return 0
    fi
    if ! tmux_runs "$1" || ! running "$2"; then
      break
    fi
    # 1 is a check that waited its 5 seconds. The others fail at once. So can an
    # outage, a 1 too, which then still cuts the wait short.
    if [[ $status -ne 1 ]]; then
      sleep 5
    fi
  done
  say "$answer"
  return 1
}

tmux_runs() {
  tmux -L "$1" has-session -t "$1" 2>/dev/null
}

# end_process <pid>: 1 when it still runs. SIGINT first, on which agy and its
# supervisor exit 0. A process gone before a signal gets none, as its pid may by
# then name another. From session.sh.
end_process() {
  local pid=$1 signal
  for signal in INT TERM; do
    # shellcheck disable=SC2310 # a predicate
    if running "$pid"; then
      say "SIG$signal to $pid"
      kill "-$signal" "$pid" 2>/dev/null || true
    fi
    # shellcheck disable=SC2310 # a predicate
    if gone "$pid"; then
      return 0
    fi
  done
  say "$pid still runs"
  return 1
}

# From session.sh.
running() {
  kill -0 "$1" 2>/dev/null
}

# gone <pid>: whether <pid> exits within end_seconds. From session.sh.
gone() {
  local waited=0
  # shellcheck disable=SC2310 # a predicate
  while running "$1"; do
    [[ $waited -lt $end_seconds ]] || return 1
    sleep 1
    waited=$((waited + 1))
  done
}

# resume_by_hand <prompt>: what the user can do when no relay did it.
resume_by_hand() {
  printf '%s\n' "end this session and resume in a fresh one with: $1"
}

log_file() {
  printf '%s\n' "${XDG_STATE_HOME:?}/antigravity-relay/$1.log"
}

say() {
  local now
  now=$(date -u +%FT%TZ)
  echo "$now antigravity-relay: $1"
}
