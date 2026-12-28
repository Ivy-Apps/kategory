# What every role, lead and flow skill receives on OpenCode, one JSON file each,
# <flavor>/<name>.json: `{flavor, name, system, messages, tools, sent}`, raw.
# Each flavor runs offline against the scripted model, which writes the files
# (scripted-model.py); probe-hooks.py plans the names from the installed config
# dir and fails the build on a lost one.
#
# `notCaptured`, flavor -> skills, names the flow skills the model may not load:
# `run` expands no typed /skill, so nothing can capture them. To see what varies
# between two runs, rebuild one flavor's own build, `entries.<flavor>`: the farm
# is links alone.
{
  pkgs,
  lib,
  # default.nix's: what headless-prelude.sh reads.
  scriptedEnv,
  # The flavors: a person's, then the two whose root has nobody there.
  local,
  headless,
  review,
  # The skill catalog, and the names of the skills that lead a flow.
  skills,
  leadSkills,
}:

let
  skillMd = import ./codegen/skill-md.nix { inherit lib; };

  # The flavor's flow skills: `right` the model may not load, `wrong` it may.
  flowSkills =
    flavor:
    lib.partition (skill: skillMd.manualOnly "${skills.all.${skill}}/SKILL.md") (
      lib.intersectLists leadSkills flavor.profile.skills
    );

  capture =
    root: flavor:
    pkgs.runCommand "${flavor.kategory.name}-captures"
      {
        nativeBuildInputs = [
          pkgs.git
          pkgs.jq
          pkgs.python3
        ];
        env = scriptedEnv // {
          kategory = lib.getExe flavor.kategory;
          config_dir = "${flavor.kategory.configDir}";
          flavor = flavor.kategory.name;
          flow_skills = builtins.toJSON (flowSkills flavor).wrong;
          probe = "${./probe-hooks.py}";
          inherit root;
        };
      }
      ''
        source "$prelude"
        capture_sessions
        cp -r "$work/captures" "$out"
      '';

  byFlavor =
    f: flavors:
    lib.listToAttrs (map (flavor: lib.nameValuePair flavor.kategory.name (f flavor)) flavors);
in
(pkgs.linkFarm "opencode-captures" (
  byFlavor (capture "plain") [ local ]
  // byFlavor (capture "headless") [
    headless
    review
  ]
)).overrideAttrs
  (old: {
    passthru = old.passthru // {
      notCaptured = byFlavor (flavor: (flowSkills flavor).right) [
        local
        headless
        review
      ];
    };
  })
