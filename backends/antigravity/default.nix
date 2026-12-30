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
# Experimental: nothing here can be launched yet, so it returns only checks,
# `scriptedEnv`, what they run agy offline with, and `hookAdapter`, which
# python-tests runs.
{
  pkgs,
  lib ? pkgs.lib,
  # The pinned antigravity-cli. Only the checks that run it force it.
  agy,
  # secrets -> the frontend, on a host that has these secrets.
  agentsFor,
  # Folders and names of the other backends' flavors: see secret-paths.nix.
  otherFlavors,
}:

let
  agents = agentsFor { };
  budget = import ./budget { inherit lib; };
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

  # What scripted-prelude.sh reads, for each check that runs agy against the
  # scripted model. The flavor is the one with every skill and the project's
  # rules.
  scriptedEnv = flavors.antigravity-kategory.launchEnv // {
    config = "${flavors.antigravity-kategory.configDir}";
    lead = flavors.antigravity-kategory.leadName;
    prelude = "${./scripted-prelude.sh}";
    scripted_model = "${./scripted-model.py}";
  };

  # A check that runs agy against the scripted model with the real `state`.
  scriptedCheck =
    name: env: script:
    scriptedCommand name env ''
      bash ${script}
      touch "$out"
    '';
  # `runCommand` with what such a run needs, and the variables `env` on top.
  scriptedCommand =
    name: env:
    pkgs.runCommand name {
      nativeBuildInputs = [
        agy
        # The wrapped one, which knows the roles.
        agents.state
        pkgs.git
        pkgs.jq
        pkgs.python3
      ];
      env = scriptedEnv // env;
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
// {
  inherit scriptedEnv;
  inherit (flavors.antigravity-kategory) hookAdapter;

  # checks.antigravity-hooks: the guards, the texts and the hand-backs, see
  # check-hooks.sh.
  checkHooks = scriptedCheck "antigravity-hooks" {
    rule_file_bytes = budget.limits.ruleFileBytes;
  } ./check-hooks.sh;
  # checks.antigravity-dead-hooks: what is refused with hooks that do not work,
  # see check-dead-hooks.sh.
  checkDeadHooks = scriptedCheck "antigravity-dead-hooks" { } ./check-dead-hooks.sh;
  # checks.probe-antigravity-hooks: the pinned agy's hook contract, as
  # checks.probe-agents-hooks is Claude Code's: see probe-hooks.py. Its output is
  # its summary line. The run is a script of its own (check-probe-hooks.sh): the
  # prelude's `fail` exits it, and set -e holds there, as it would not in the
  # `if`.
  checkProbeHooks =
    scriptedCommand "probe-antigravity-hooks"
      {
        events = builtins.toJSON agents.hooks.vocabulary.events;
        probe = "${./probe-hooks.py}";
      }
      ''
        summary="probe-agents-hooks: antigravity ${agy.version}"
        if bash ${./check-probe-hooks.sh}; then
          echo "$summary PASS" | tee "$out"
        else
          echo "$summary FAIL"
          exit 1
        fi
      '';
}
