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
# Experimental. The gaps: docs/KATEGORY.md.
{
  pkgs,
  lib ? pkgs.lib,
  # The pinned package of agy. Only the packages and the checks that run it force
  # it.
  antigravity-cli,
  # secrets -> the frontend, on a host that has these secrets.
  agentsFor,
  # Folders and names of the other backends' flavors: see secret-paths.nix.
  otherFlavors,
}:

let
  agy = import ./hooks/zsh.nix { inherit pkgs lib; } antigravity-cli;
  agents = agentsFor { };
  budget = import ./budget { inherit lib; };
  flavorFor =
    secrets:
    import ./flavor.nix {
      inherit pkgs lib agy;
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
    antigravity-kategory-headless = {
      profiles = localProfiles ++ [ agents.profiles.headless ];
      interactive = false;
    };
    antigravity-kategory-review = {
      profiles = [
        agents.profiles.base
        agents.profiles.headless
      ];
      projectRules = false;
      interactive = false;
    };
  };

  # What scripted-prelude.sh reads, for each check that runs agy against the
  # scripted model. The flavor is the one with every skill and the project's
  # rules.
  scriptedEnv = flavors.antigravity-kategory.launchEnv // {
    config = "${flavors.antigravity-kategory.configDir}";
    lead = flavors.antigravity-kategory.leadName;
    settings_filter = "${./launch/settings.jq}";
    prelude = "${./scripted-prelude.sh}";
    scripted_model = "${./scripted-model.py}";
  };

  # What the prelude's `as_user` reads on top, for a check that starts a launcher:
  # the launcher's GC root needs a Nix store that knows the config folders, the
  # flavors' and `others`.
  launcherEnv = others: {
    nix_store = lib.getExe' pkgs.nix "nix-store";
    registration = "${
      pkgs.closureInfo {
        rootPaths = lib.mapAttrsToList (_: flavor: flavor.configDir) flavors ++ others;
      }
    }/registration";
  };

  # A flavor's config folder with hooks that agy never loads, about which it says
  # nothing.
  deadConfig =
    configDir:
    pkgs.runCommand "${configDir.name}-dead-hooks" { } ''
      cp -r ${configDir} "$out"
      chmod -R u+w "$out"
      rm "$out"/hooks/*/hooks.json
      grep -rlF ${configDir} "$out" | xargs sed -i "s|${configDir}|$out|g"
    '';

  # agy and the scripted model each listen on loopback, which the macOS sandbox
  # denies.
  loopback = lib.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
    __darwinAllowLocalNetworking = true;
  };

  # A build that runs agy against the scripted model with the real `state`.
  # `env` is the variables the command takes on top of `scriptedEnv`.
  scriptedBuild =
    name: env: command:
    pkgs.runCommand name (
      loopback
      // {
        nativeBuildInputs = [
          agy
          # The wrapped one, which knows the roles.
          agents.state
          pkgs.git
          pkgs.jq
          pkgs.python3
        ];
        env = scriptedEnv // env;
      }
    ) command;

  # The same for a check, a script with no output.
  scriptedCheck =
    name: env: script:
    scriptedBuild name env ''
      bash ${script}
      touch "$out"
    '';

  manifests = lib.mapAttrs (_: flavor: flavor.manifest) flavors;

  captures = import ./captures.nix {
    inherit
      pkgs
      lib
      scriptedBuild
      flavors
      ;
    inherit (agents.manifest [ manifests ]) installed;
    inherit (agents) leads;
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
    loopback
    ;
}
// {
  # The packages, each the launcher of its flavor.
  kategory = flavors.antigravity-kategory.launcher;
  kategoryHeadless = flavors.antigravity-kategory-headless.launcher;
  kategoryReview = flavors.antigravity-kategory-review.launcher;
  # Flavor name -> its entry in `agents.manifest`.
  flavors = manifests;
  # For `python-tests`.
  inherit (flavors.antigravity-kategory) hookAdapter;

  # checks.antigravity-launch: the launcher with a fake agy, see
  # launch/launch.bats.
  checkLaunch =
    pkgs.runCommand "antigravity-launch"
      {
        nativeBuildInputs = [
          pkgs.bats
          pkgs.jq
        ];
        env =
          import ./launch/programs.nix {
            inherit pkgs lib;
            agentHook = agents.hooks.module;
            hookModules = flavors.antigravity-kategory.hookModules;
          }
          // {
            BATS_LIB_PATH = "${../../tools/shell-check}";
            keyed_json_update = lib.getExe (import ../../tools/keyed-json { inherit pkgs; });
          };
      }
      ''
        bats --formatter tap ${./launch}/launch.bats
        touch "$out"
      '';

  # checks.antigravity-hooks: the guards, the texts and the hand-backs, see
  # check-hooks.sh.
  checkHooks = scriptedCheck "antigravity-hooks" {
    rule_file_bytes = budget.limits.ruleFileBytes;
  } ./check-hooks.sh;
  # checks.antigravity-dead-hooks: what is refused with hooks that do not work,
  # see check-dead-hooks.sh.
  checkDeadHooks = scriptedCheck "antigravity-dead-hooks" { } ./check-dead-hooks.sh;
  # checks.antigravity-e2e: the packages as a user starts them, see check-e2e.sh.
  checkE2e = scriptedCheck "antigravity-e2e" (
    launcherEnv [ ]
    // {
      kategory = lib.getExe flavors.antigravity-kategory.launcher;
      review = lib.getExe flavors.antigravity-kategory-review.launcher;
    }
  ) ./check-e2e.sh;
  # checks.antigravity-launcher: the packages in a hostile place, and with hooks
  # that do not load, see check-launcher.sh.
  checkLauncher =
    let
      dead = lib.mapAttrs (_: flavor: flavor.launcherFor (deadConfig flavor.configDir)) flavors;
    in
    scriptedCheck "antigravity-launcher" (
      launcherEnv (lib.mapAttrsToList (_: launcher: launcher.configDir) dead)
      // {
        kategory = lib.getExe flavors.antigravity-kategory.launcher;
        dead_kategory = lib.getExe dead.antigravity-kategory;
        dead_headless = lib.getExe dead.antigravity-kategory-headless;
        dead_review = lib.getExe dead.antigravity-kategory-review;
      }
    ) ./check-launcher.sh;
  # checks.probe-antigravity-hooks: the pinned agy's hook contract, as
  # checks.probe-agents-hooks is Claude Code's: see probe-hooks.py. Its output is
  # its summary line, by check-probe-summary.sh.
  checkProbeHooks = scriptedCheck "probe-antigravity-hooks" {
    agy_version = agy.version;
    events = builtins.toJSON agents.hooks.vocabulary.events;
    probe = "${./probe-hooks.py}";
    probe_run = "${./check-probe-hooks.sh}";
  } ./check-probe-summary.sh;

  # For apps/agent-context's delivery check, which compares what each agent
  # receives with what we built:
  # - `captures`: what the lead and every role and skill of each flavor receive,
  #   one JSON file each, captured from the real agy offline: see captures.nix;
  # - `records`: the committed record of agy's own text in them, one
  #   <flavor>.lock per flavor;
  # - `expected`: where a flavor may differ from the manifest.
  delivery = {
    inherit captures;
    records = ./records;
    expected = {
      # The roles started as the session's own agent: they receive what they do
      # when spawned.
      inherit (captures) notCaptured;
      # Every captured name receives exactly what is installed for it.
      deviations = { };
    };
  };
}
