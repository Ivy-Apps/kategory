# What the lead and every role and skill receive on Antigravity, one JSON file
# each, <flavor>/<name>.json: `{flavor, name, system, messages, tools, sent}`,
# its texts as agy sent them. Each flavor runs offline against the scripted model
# (capture-requests.sh). The names are the contexts `agents.manifest` says the
# flavor installs.
#
# `notCaptured`, flavor -> names, holds the roles that lead a flow, started as
# the session's own agent: agy gives them the role's file alone, as it does when
# they are spawned, and `role/<name>` is the capture of that. To see what varies
# between two runs, rebuild one flavor's own build, `entries.<flavor>`: the farm
# is links alone.
{
  pkgs,
  lib,
  # name -> env -> command -> a build that runs agy against the scripted model:
  # default.nix's.
  scriptedBuild,
  # Flavor name -> the flavor, and what the manifest says each installs.
  flavors,
  installed,
  # Each flow -> the role that leads it.
  leads,
}:

let
  capture =
    flavor:
    { configDir, leadName, ... }:
    scriptedBuild "${flavor}-captures" {
      inherit flavor;
      config = "${configDir}";
      lead = leadName;
      names = lib.concatLines (names flavor);
      kernel_lines = builtins.toJSON kernelLines;
    } "bash ${./capture-requests.sh}";

  # Name -> the line the kernel's hook adds to its request (kernel/app/App/Show.hs),
  # word for word.
  kernelLines = {
    "role/engineer" =
      "state: this lead's run is driven by `state`. Its first command is the `state init` line in its prompt, as written; then `state next`, until it prints DONE.";
  }
  // lib.genAttrs [
    "skill/10x-engineer"
    "skill/architect"
    "skill/engineer"
    "skill/upgrader"
  ] (_: "state: this skill begins with `state`: `state init ...`, then `state next`.");

  # The manifest's strings carry the built files as context, which a name does
  # not need. Each part of a split skill has the skill's name.
  names =
    flavor:
    lib.unique (
      map builtins.unsafeDiscardStringContext (
        lib.catAttrs "context" (lib.attrValues installed.${flavor}.files)
      )
    );

  leadingRoles =
    flavor:
    let
      mode = if lib.elem "lead/headless" (names flavor) then "lead/headless" else "lead";
    in
    map (role: "${mode}/${role}") (
      lib.filter (role: lib.elem "role/${role}" (names flavor)) (lib.unique (lib.attrValues leads))
    );
in
(pkgs.linkFarm "antigravity-captures" (lib.mapAttrs capture flavors)).overrideAttrs (old: {
  passthru = old.passthru // {
    notCaptured = lib.mapAttrs (flavor: _: leadingRoles flavor) flavors;
  };
})
