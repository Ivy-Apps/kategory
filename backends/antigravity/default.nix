# Google Antigravity's CLI, agy, as three flavors (see flavor.nix), the same as
# OpenCode's:
#
# - antigravity-kategory: the base, qa and tenx profiles plus the host's local
#   slot, for a person at a terminal;
# - antigravity-kategory-headless: the same plus the headless profile, for a run
#   with nobody there, such as a CI job;
# - antigravity-kategory-review: headless without the qa, tenx and local
#   profiles, for a PR review in CI. The reviewed PR is untrusted input, so its
#   agents do not get the repo's own CLAUDE.md and AGENTS.md as rules.
#
# Experimental: nothing here can be launched yet, so it returns only checks.
{
  pkgs,
  lib ? pkgs.lib,
  # The pinned antigravity-cli. Only `checkValidate` forces it.
  agy,
  # secrets -> the frontend, on a host that has these secrets.
  agentsFor,
  # Folders and names of the other backends' flavors: see secret-paths.nix.
  otherFlavors,
}:

let
  agents = agentsFor { };
  flavorFor =
    secrets:
    import ./flavor.nix {
      inherit pkgs lib;
      agents = agentsFor secrets;
      secretPaths = import ./secret-paths.nix {
        inherit lib otherFlavors;
        flavorNames = lib.attrNames definitions;
      };
    };
  inherit (flavorFor { }) mkFlavor refusals;

  localProfiles = [
    agents.profiles.base
    agents.profiles.qa
    agents.profiles.tenx
    agents.profiles.local
  ];

  flavors = lib.mapAttrs (name: flavor: mkFlavor (flavor // { inherit name; })) definitions;
  definitions = {
    antigravity-kategory.profiles = localProfiles;
    antigravity-kategory-headless.profiles = localProfiles ++ [ agents.profiles.headless ];
    antigravity-kategory-review = {
      profiles = [
        agents.profiles.base
        agents.profiles.headless
      ];
      projectRules = false;
    };
  };
in
import ./check.nix {
  inherit
    pkgs
    lib
    agy
    agents
    flavors
    mkFlavor
    flavorFor
    refusals
    ;
}
