# state-listener-start: claude-kategory's SessionStart hook, which starts
# `state listener` detached (start.sh). `state` is a store path, as the
# sleeper's is: the settings that name this script were built with it.
# `port` is the one the flavors' telemetry env exports to (telemetry.nix).
{
  pkgs,
  lib,
  # The installed kernel command (frontend).
  state,
  port,
}:

let
  shellCheck = import ../../../tools/shell-check { inherit pkgs; };
in
shellCheck.writeShellApplication {
  name = "state-listener-start";
  runtimeInputs = [ pkgs.coreutils ];
  text = lib.concatLines [
    (lib.toShellVars {
      state = lib.getExe state;
      inherit port;
    })
    (shellCheck.fragment ./start.sh)
    "main"
  ];
}
