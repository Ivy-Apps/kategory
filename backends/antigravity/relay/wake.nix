# antigravity-wake: wakes a lead that stopped too early (wake.sh). `agy` is the
# one on PATH, which the launcher set: so the config, which names this program,
# builds without it.
{
  pkgs,
  lib,
  # The installed kernel command (frontend).
  state,
  # How long it sleeps before its check.
  sleepSeconds,
}:

let
  shellCheck = import ../../../tools/shell-check { inherit pkgs; };
in
shellCheck.writeShellApplication {
  name = "antigravity-wake";
  runtimeInputs = [ pkgs.coreutils ];
  text = lib.concatLines [
    (lib.toShellVars {
      state = lib.getExe state;
      sleep_seconds = sleepSeconds;
    })
    (shellCheck.fragment ./message.sh)
    (shellCheck.fragment ./wake.sh)
    ''main "$@"''
  ];
}
