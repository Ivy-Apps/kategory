# checks.opencode: opencode-kategory run offline, with HOME in the build dir,
# against what it promises. See check.sh.
{
  pkgs,
  lib,
  kategory,
  # name -> tier, null where the role inherits its spawner's model.
  tiers,
  # The roles that lead a flow.
  leadRoles,
  # The profile's skill names.
  skills,
  # A rendered role that may only read.
  readOnlyRole,
  # The V2-only tools the flavor denies, as permission patterns.
  v2OnlyTools,
}:

pkgs.runCommand "opencode-check"
  {
    nativeBuildInputs = [
      pkgs.jq
      pkgs.curl
      pkgs.python3
    ];
    env = {
      kategory = lib.getExe kategory;
      plugin = "${kategory.configDir}/plugin/kategory.js";
      read_only_role = readOnlyRole;
      tiers = builtins.toJSON tiers;
      lead_roles = builtins.toJSON leadRoles;
      skills = builtins.toJSON skills;
      v2_only_tools = builtins.toJSON v2OnlyTools;
      prelude = "${./headless-prelude.sh}";
      scripted_model = "${./scripted-model.py}";
    };
  }
  ''
    bash ${./check.sh}
    touch "$out"
  ''
