# chief: what the agent leading a fleet run starts and steers its agents with
# (chief.sh). One per flavor, like claude-relay. `state` comes from the
# caller's PATH, so a chief session and the agents it starts run one kernel.
{
  pkgs,
  lib,
  # claude-sessions, which tells whether a session runs.
  sessions,
  # `claude`, the flavor's command line: no verb here starts a session yet.
  ...
}:

let
  shellCheck = import ../../shell-check { inherit pkgs; };
in
shellCheck.writeShellApplication {
  name = "chief";
  text = lib.concatLines [
    (lib.toShellVars { sessions_program = lib.getExe sessions; })
    (shellCheck.fragment ./chief.sh)
    ''main "$@"''
  ];
}
