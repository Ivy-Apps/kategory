# claude-relay: starts the session that takes a run on after its lead's
# context handover, then ends the lead's (relay.sh). A Claude Code session
# finds it by name through AGENT_RELAY, which `state next` reads: never a
# store path, so a session started before a deploy runs today's, and a probe
# can name its own.
{
  pkgs,
  lib,
  # The successor's command line before `--remote-control`: Claude Code and
  # the flags its flavor starts with. The environment carries the rest.
  claude,
  # Seconds the successor must outlive its start before the predecessor ends.
  settleSeconds ? 5,
  # Seconds the predecessor gets to exit on each signal.
  endSeconds ? 60,
  # Seconds the end waits for the successor to bind the run, then for the
  # predecessor's turn to end, before it signals.
  bindSeconds ? 60,
  idleSeconds ? 30,
}:

let
  shellCheck = import ../../../tools/shell-check { inherit pkgs; };
in
shellCheck.writeShellApplication {
  name = "claude-relay";
  runtimeInputs = [
    pkgs.tmux
    pkgs.jq
    pkgs.git
    pkgs.coreutils
    pkgs.gnused
  ];
  text = lib.concatLines [
    (lib.toShellVars {
      inherit claude;
      settle_seconds = settleSeconds;
      end_seconds = endSeconds;
      bind_seconds = bindSeconds;
      idle_seconds = idleSeconds;
    })
    (shellCheck.fragment ./trust.sh)
    (shellCheck.fragment ./session.sh)
    (shellCheck.fragment ./relay.sh)
    ''main "$@"''
  ];
}
