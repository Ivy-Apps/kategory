# What every role, lead and skill receives on OpenCode, one JSON file each,
# <flavor>/<name>.json: `{flavor, name, system, messages, tools, sent}`, raw.
# Each flavor runs offline against the scripted model, which writes the files
# (scripted-model.py). The names are the contexts `agents.manifest` says the
# flavor installs; probe-hooks.py plans a session for each and fails the build
# on a lost one.
#
# `notCaptured`, flavor -> names, holds the skills the model may not load:
# `run` expands no typed /skill, so nothing can capture them. To see what varies
# between two runs, rebuild one flavor's own build, `entries.<flavor>`: the farm
# is links alone.
{
  pkgs,
  lib,
  # default.nix's: what headless-prelude.sh reads.
  scriptedEnv,
  # Each flavor's program, and what the manifest says each flavor installs.
  kategories,
  installed,
  # The skill catalog.
  skills,
}:

let
  skillMd = import ./codegen/skill-md.nix { inherit lib; };

  capture =
    kategory:
    pkgs.runCommand "${kategory.name}-captures"
      {
        nativeBuildInputs = [
          pkgs.git
          pkgs.jq
          pkgs.python3
        ];
        env = scriptedEnv // {
          kategory = lib.getExe kategory;
          flavor = kategory.name;
          names = builtins.toJSON (split kategory).wrong;
          probe = "${./probe-hooks.py}";
        };
      }
      ''
        source "$prelude"
        capture_sessions
        cp -r "$work/captures" "$out"
      '';

  # The flavor's names: `right` the skills the model may not load, `wrong` the
  # ones to capture.
  split =
    kategory:
    lib.partition (
      name:
      lib.hasPrefix "skill/" name
      && skillMd.manualOnly "${skills.all.${lib.removePrefix "skill/" name}}/SKILL.md"
    ) (names installed.${kategory.name}.files);

  # A headless flavor's roles receive what the plain one's do, so they are
  # captured once. The manifest's strings carry the built files as context,
  # which a name does not need.
  names =
    files:
    let
      all = map builtins.unsafeDiscardStringContext (lib.catAttrs "context" (lib.attrValues files));
    in
    if lib.elem "lead/plain" all then all else lib.filter (name: !lib.hasPrefix "role/" name) all;

  byFlavor =
    f: lib.listToAttrs (map (kategory: lib.nameValuePair kategory.name (f kategory)) kategories);
in
(pkgs.linkFarm "opencode-captures" (byFlavor capture)).overrideAttrs (old: {
  passthru = old.passthru // {
    notCaptured = byFlavor (kategory: (split kategory).right);
  };
})
