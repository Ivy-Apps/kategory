# antigravity-relay: starts the session that takes a run on after its lead's
# context handover, then leaves one of the two (relay.sh). The launcher puts it on
# PATH and names it in AGENT_RELAY. `state` and `agy` are the ones on PATH, which
# the launcher set.
{
  pkgs,
  lib,
  # How long the new session has to take the run over.
  bindSeconds,
  # How long the old session's turn has to end, then its process on each signal.
  idleSeconds ? 30,
  endSeconds ? 60,
}:

let
  shellCheck = import ../../../tools/shell-check { inherit pkgs; };
in
shellCheck.writeShellApplication {
  name = "antigravity-relay";
  runtimeInputs = [
    pkgs.tmux
    pkgs.coreutils
    pkgs.gnused
  ];
  text = lib.concatLines [
    (lib.toShellVars {
      bind_seconds = bindSeconds;
      idle_seconds = idleSeconds;
      end_seconds = endSeconds;
    })
    (shellCheck.fragment ./message.sh)
    (shellCheck.fragment ./relay.sh)
    ''main "$@"''
  ];
}
