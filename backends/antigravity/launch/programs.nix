# agent_names.py and supervise.py, in one folder as one imports the other, and
# the Python that has what they import.
{
  pkgs,
  lib,
  agentHook,
  hookModules,
}:
{
  python = lib.getExe (
    pkgs.python3.withPackages (ps: [
      ps.pyyaml
      agentHook
      hookModules
    ])
  );
  programs = "${lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./agent_names.py
      ./supervise.py
    ];
  }}";
}
