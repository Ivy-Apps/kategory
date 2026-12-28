# shellcheck shell=bash disable=SC2154 # set by default.nix's toShellVars: the assembled script is checked whole
# state-listener-start: starts `state listener` ($state) on $port detached,
# so it outlives the session, and exits 0 at once. A listener already on the port
# makes the new one fail to bind and exit, so a second start is harmless.
#
# Silent: a SessionStart hook's stdout reaches the model. The listener's
# stdout goes nowhere and its stderr to listener.log beside the run store.
# None of the hook's pipes stays open in it, or Claude would wait on them.
#
# Its env is only what it needs: the session's holds API tokens.

main() {
  local dir=${XDG_STATE_HOME:-$HOME/.local/state}/state
  local -a scope=() keep=("HOME=$HOME" "PATH=$PATH")
  if [ -n "${XDG_STATE_HOME-}" ]; then
    keep+=("XDG_STATE_HOME=$XDG_STATE_HOME")
  fi
  # Under a user systemd its own scope, so stopping the session's unit does
  # not kill it. macOS has neither.
  if systemctl --user show-environment >/dev/null 2>&1; then
    scope=(systemd-run --user --scope --collect --quiet --)
  fi
  # For the user only, as the run store in it may hold a secret from a blocked
  # command. A dir already there keeps its mode.
  (umask 077 && mkdir -p "$dir")
  # A subshell detaches it: macOS has no setsid.
  (
    nohup "${scope[@]}" env -i "${keep[@]}" "$state" listener --port "$port" \
      >/dev/null 2>>"$dir/listener.log" </dev/null &
  )
}
