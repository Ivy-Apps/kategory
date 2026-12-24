# chief: what the agent leading a fleet run starts and steers its agents with
# (chief.sh). One per flavor, like claude-relay: a session it starts begins
# with its flavor's flags. `state` comes from the caller's PATH, so a chief
# session and the agents it starts run one kernel.
{
  pkgs,
  lib,
  # The session's command line before its own flags: Claude Code and the flags
  # its flavor starts with. The environment carries the rest.
  claude,
  # claude-sessions, which tells whether a session runs.
  sessions,
  # The folder `chief admin` opens its session in, or null: then it opens none.
  adminFolder,
}:

let
  shellCheck = import ../../shell-check { inherit pkgs; };
in
assert lib.assertMsg (
  adminFolder == null || (lib.isString adminFolder && lib.hasPrefix "/" adminFolder)
) "adminFolder is not null or an absolute path in a string";
shellCheck.writeShellApplication {
  name = "chief";
  runtimeInputs = [
    sessions
    pkgs.tmux
    pkgs.jq
    pkgs.git
    # macOS ships none.
    pkgs.flock
    pkgs.coreutils
    pkgs.gnused
  ];
  text = lib.concatLines [
    (lib.toShellVars {
      inherit claude;
      sessions_program = lib.getExe sessions;
      # Empty for null.
      admin_folder = toString adminFolder;
      # How long a command waits for the one before it.
      lock_seconds = 60;
      # How long a started session gets to show as running: 0.3 to 0.8 s
      # measured on an idle machine.
      confirm_seconds = 15;
      # How long a watch waits for the older one it ended: a `gh` that one
      # started outlives it, and keeps its lock until it exits.
      watch_seconds = 15;
      # session.sh's, for ending a process. An archive may wait it twice, once
      # a signal, inside the 120 s an agent's Bash call gets by default.
      end_seconds = 25;
    })
    (shellCheck.fragment ../relay/trust.sh)
    (shellCheck.fragment ../relay/session.sh)
    (shellCheck.fragment ./archive.sh)
    (shellCheck.fragment ./admin.sh)
    (shellCheck.fragment ./chief.sh)
    ''main "$@"''
  ];
}
