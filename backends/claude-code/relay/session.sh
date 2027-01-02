# shellcheck shell=bash disable=SC2154 # set by the script that splices it in: the assembled script is checked whole
# Starting and ending a Claude Code session from outside it: a dir's trust, a
# detached start under Remote Control in a tmux server of its own, and an end
# that Remote Control archives. Shared by the scripts that launch sessions,
# spliced in after trust.sh, whose answers it records. Each sets
#   claude       Claude Code's command line, an array: the program and the
#                flags its flavor starts with
#   end_seconds  how long a process gets to exit on each signal

# main_checkout <dir>: its repository's main checkout; outside a repository
# none, so empty, which is never trusted.
main_checkout() {
  local worktrees
  worktrees=$(git -C "$1" worktree list --porcelain) || worktrees=
  sed -n '1s/^worktree //p' <<<"$worktrees"
}

# trust_worktree <dir> <main checkout, or empty>: Claude Code trusts a folder
# whose own record or a parent's accepted the dialog, its walk up stopping at
# the git root. A 10x worktree lives outside its repository, so it is trusted
# here when the repository's main checkout is: the user approves a repository
# once, never each worktree. A 10x run dir, ~/.10x/<run> as the 10x skill
# creates it (10x-engineer/SKILL.md), is its own repository with a name no
# one knows ahead, so it is trusted as it is: only the harness makes dirs
# there. One level only: deeper dirs are a run's worktrees, the rule above.
# This reads prior state on purpose (Keyed): a repository's approval is the
# user's alone.
trust_worktree() {
  local dir=$1 main=$2
  # shellcheck disable=SC2310 # predicates
  if trusted "$dir"; then
    record_answers "$dir" dialogs_seen
  elif trusted "$main" || [ "${dir%/*}" -ef "$HOME/.10x" ]; then
    record_answers "$dir" trust "$dir"
  else
    return 1
  fi
}

# record_answers <dir> <write...>: runs the write of trust.sh that leaves a
# session in <dir> nothing to ask. It is read back, and tried once more if
# Claude Code wrote the file over it meanwhile.
record_answers() {
  local dir=$1 attempt
  shift
  for attempt in 1 2; do
    # shellcheck disable=SC2310 # a failed write is retried, as one written over
    "$@" && asks_nothing "$dir" && return 0
    echo "${0##*/}: trust write $attempt of 2 did not hold" >&2
  done
  return 1
}

# trust_or_refuse <dir> <what to do once the user trusted it>: trusts <dir>, or
# ends the script with exit 2 and how the user trusts it.
trust_or_refuse() {
  local dir=$1 next=$2 main
  main=$(main_checkout "$dir")
  # shellcheck disable=SC2310 # a predicate
  if ! trust_worktree "$dir" "$main"; then
    echo "${0##*/}: $dir is not trusted, so a session there would wait on Claude Code's trust dialog" >&2
    echo "fix: start Claude Code once in ${main:-$dir} and trust it, then $next" >&2
    exit 2
  fi
}

# linux-systemd, linux or darwin: where a session starts, as a run's log records it.
platform_of() {
  local os
  os=$(uname -s)
  os=${os,,}
  if [ "$os" = linux ] && systemctl --user show-environment >/dev/null 2>&1; then
    echo linux-systemd
  else
    echo "$os"
  fi
}

# start_session <dir> <tmux name> <platform> <session name> <prompt> [claude flag...]:
# a session, detached, in <dir>, which must exist: tmux -c on a missing dir
# starts it in $HOME instead, silently. Under systemd its tmux server leaves
# the caller's cgroup, which a Remote Control server's stop would otherwise
# kill. systemd names that scope: under a name of ours, a process the last
# session of the same tmux name left behind would keep the unit loaded and the
# next start refused. It starts in CLAUDE_RELAY_PERMISSION_MODE, the mode its
# flavor's wrapper saw the first session start in, and inherits the variable
# for the relay after it.
start_session() {
  local dir=$1 tmux_name=$2 platform=$3
  shift 3
  local -a scope=() cleared=() command=()
  dir=$(tmux_literal "$dir")
  if [ "$platform" = linux-systemd ]; then
    # Its own expansion would put a variable's value in a prompt that names it.
    scope=(systemd-run --user --scope --collect --quiet --expand-environment=no
      --description="$tmux_name" --)
  fi
  session_env
  session_command "$@"
  # Nobody sits at the tmux terminal: without this a question's push is held
  # for the 60 s after any input.
  env "${cleared[@]}" CLAUDE_CODE_DISABLE_NOTIFICATION_PRESENCE_CHECK=1 \
    "${scope[@]}" tmux -L "$tmux_name" new-session -d -s "$tmux_name" -c "$dir" -x 200 -y 50 \
    "${command[@]}"
}

# tmux_literal <text>: <text> for an argument tmux expands as a format, where a
# folder named d#(cmd) would run cmd and be another folder. Such are the -c and
# -s of new-session and the command of run-shell; -L, -t and run-shell's -c are
# not, and our tmux names are made of ids, with no # in them. Not covered: tmux
# keeps a # before a [ as it is, so doubled there it stays two.
tmux_literal() {
  tmux_word "${1//\#/\#\#}"
}

# tmux_word <text>: <text> for any argument of a tmux command, which tmux ends
# at an argument whose last character is a ;. It drops the \ this puts before it.
tmux_word() {
  printf '%s\n' "${1/%;/\\;}"
}

# tmux_runs <tmux name>: whether the session start_session gave that name is open.
tmux_runs() {
  tmux -L "$1" has-session -t "$1" 2>/dev/null
}

# session_command <session name> <prompt> [claude flag...]: sets the caller's
# `command` to the Claude Code command line that starts the session.
session_command() {
  local name=$1 prompt=$2
  shift 2
  local -a mode=()
  if [ -n "${CLAUDE_RELAY_PERMISSION_MODE-}" ]; then
    mode=(--permission-mode "$CLAUDE_RELAY_PERMISSION_MODE")
  fi
  # tmux sets both in the pane, and they win over TMUX_TMPDIR: a bare tmux
  # kill-server in the agent's shell would end this very session.
  command=(env -u TMUX -u TMUX_PANE "${claude[@]}" "${mode[@]}" "$@" --remote-control "$name" "$prompt")
}

# Sets the caller's `cleared` to the `env -u` arguments for what names the
# calling session: Claude Code sets these for every child, and with
# CLAUDE_CODE_CHILD_SESSION set the new session writes no transcript. Every
# CLAUDE_CODE_* goes, so a session variable a later version adds goes too, but
# CLAUDE_CODE_RETRY_WATCHDOG: the factory's sessions wait out rate and usage
# limits. PATH, GH_TOKEN, CLAUDE_CONFIG_DIR, AGENT_RELAY and
# CLAUDE_RELAY_PERMISSION_MODE carry over.
# Auth and provider variables go too, and nothing is lost by it: the session
# runs --remote-control, which needs the claude.ai login (Claude Code 2.1.332
# refuses an inference-only CLAUDE_CODE_OAUTH_TOKEN for it), so a Bedrock or
# Vertex install starts no Remote Control session either way.
session_env() {
  local var
  for var in "${!CLAUDE_CODE_@}"; do
    [ "$var" = CLAUDE_CODE_RETRY_WATCHDOG ] || cleared+=(-u "$var")
  done
  for var in CLAUDECODE CLAUDE_PID CLAUDE_EFFORT SESSION_INGRESS_URL STATE_SESSION; do
    cleared+=(-u "$var")
  done
}

# end_process <pid>: ends the Claude Code process <pid> so Remote Control
# archives its session and the phone's list drops it; 1 when it still runs.
# SIGINT: Claude Code exits 0 on it, in a terminal and as a Remote Control
# server's child, whose server archives it only on exit 0. SIGTERM, which
# archives a terminal session but leaves a server's child listed, only if
# SIGINT did not end it. Never SIGKILL: nothing is archived then. A process
# gone before a signal is already ended: the rest is skipped, as its pid may
# by then name another process.
end_process() {
  local pid=$1 signal now
  for signal in INT TERM; do
    # shellcheck disable=SC2310 # a predicate
    if running "$pid"; then
      now=$(date -u +%FT%TZ)
      echo "$now ${0##*/}: SIG$signal to $pid"
      kill "-$signal" "$pid" 2>/dev/null || true
    fi
    # shellcheck disable=SC2310 # a predicate
    if gone "$pid"; then
      return 0
    fi
  done
  echo "${0##*/}: $pid still runs" >&2
  return 1
}

running() {
  kill -0 "$1" 2>/dev/null
}

# gone <pid>: whether <pid> exits within end_seconds.
gone() {
  local waited=0
  # shellcheck disable=SC2310 # a predicate
  while running "$1"; do
    [ "$waited" -lt "$end_seconds" ] || return 1
    sleep 1
    waited=$((waited + 1))
  done
}
