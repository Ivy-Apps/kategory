# This backend's own guards, put before a folded profile's hooks. First, as a
# deny must come before the hook that records a spawn, and a command that names a
# secret is told that before anything else.
{
  pkgs,
  lib,
  agents,
  # The translator's own Python modules, from adapter.nix.
  modules,
  # The flavor's rosters.json.
  rostersFile,
  # What secret-paths.nix gives.
  secretPaths,
}:

let
  inherit (import ../secret-guard-paths.nix { inherit lib; }) guardPaths;

  # flake8 off: `python-lint` and `python-types` are the Python gate.
  rosterGuard = pkgs.writers.writePython3Bin "roster-guard" {
    doCheck = false;
    libraries = [
      agents.hooks.module
      modules
    ];
  } (builtins.readFile ./roster-guard.py);

  guards = [
    {
      name = "antigravity-roster";
      tools = [ "delegate" ];
      command = [
        (lib.getExe rosterGuard)
        "${rostersFile}"
      ];
    }
    {
      name = "antigravity-secret";
      tools = [ "shell" ];
      command = [
        (lib.getExe agents.guards.secret)
        (builtins.toJSON {
          paths = guardPaths secretPaths;
          vars = [ ];
        })
      ];
    }
  ];
in
# A profile's hooks, as `agents.fold` gives them -> the same with the guards, for
# `agents.hooks.manifest`.
hooks: hooks // { beforeTool = guards ++ hooks.beforeTool; }
