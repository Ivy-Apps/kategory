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
  flavorFor = flavorWith wake;
  # The program that wakes a lead -> flavorFor.
  flavorWith =
    wake: secrets:
    import ./flavor.nix {
      inherit
        pkgs
        lib
        agy
        wake
        ;
      agents = agentsFor secrets;
      secretPaths = import ./secret-paths.nix {
        inherit lib otherFlavors;
        flavorNames = lib.attrNames definitions;
      };
    };
  inherit (flavorFor { }) mkFlavor refusals;

  # It sleeps a minute past the kernel's stall threshold, as Claude Code's does:
  # an event logged just after the turn's end must not make its check fall short.
  wake = import ./relay/wake.nix {
    inherit pkgs lib;
    inherit (agents) state;
    sleepSeconds = (lib.importJSON agents.state.stall).seconds + 60;
  };

  localProfiles = [
    agents.profiles.base
    agents.profiles.qa
    agents.profiles.tenx
    agents.profiles.local
  ];

  flavors = flavorsWith wake;
  # The program that wakes a lead -> every flavor, on a host with no secrets.
  flavorsWith =
    wake:
    let
      inherit (flavorWith wake { }) mkFlavor;
    in
    lib.mapAttrs (name: flavor: mkFlavor (flavor // { inherit name; })) definitions;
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

  # A check that runs agy against the scripted model with the real `state`.
  # `env` is the variables the script takes on top of `scriptedEnv`.
  scriptedCheck =
    name: env: script:
    pkgs.runCommand name
      (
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
      )
      ''
        bash ${script}
        touch "$out"
      '';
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
  flavors = lib.mapAttrs (_: flavor: flavor.manifest) flavors;
  # The scripts no check lints whole, for `shell-embedded`.
  embedded = [
    wake
    flavors.antigravity-kategory.launcher.relay
  ];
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
  # checks.antigravity-relay: a full lead hands over, a stopped one is woken, see
  # check-relay.sh.
  checkRelay =
    let
      quickWake = import ./relay/wake.nix {
        inherit pkgs lib;
        state = quickState;
        sleepSeconds = 1;
      };
      # The real `state`, but for the kernel's half hour: a lead is woken once the
      # check has put a `wake-once` in the store, and not again. A `wake-hold`
      # there keeps the answer back.
      quickState = (import ../../tools/shell-check { inherit pkgs; }).writeShellApplication {
        name = "state";
        runtimeInputs = [ pkgs.coreutils ];
        text = ''
          [[ "''${1-} ''${2-}" == "wake check" ]] || exec ${lib.getExe agents.state} "$@"
          echo checked >>"$XDG_STATE_HOME/wake-checks"
          while [[ -e $XDG_STATE_HOME/wake-hold ]]; do sleep 0.1; done
          rm "$XDG_STATE_HOME/wake-once" 2>/dev/null || exit 0
          echo WAKE-REMINDER >&2 && exit 2
        '';
      };
      quick = (flavorsWith quickWake).antigravity-kategory;
      dead = quick.launcherFor (deadConfig quick.configDir);
    in
    scriptedCheck "antigravity-relay" (
      launcherEnv [
        quick.configDir
        dead.configDir
      ]
      // {
        config = "${quick.configDir}";
        kategory = lib.getExe quick.launcher;
        dead_kategory = lib.getExe dead;
        tmux = lib.getExe pkgs.tmux;
      }
    ) ./check-relay.sh;
  # checks.probe-antigravity-hooks: the pinned agy's hook contract, as
  # checks.probe-agents-hooks is Claude Code's: see probe-hooks.py. Its output is
  # its summary line, by check-probe-summary.sh.
  checkProbeHooks = scriptedCheck "probe-antigravity-hooks" {
    agy_version = agy.version;
    events = builtins.toJSON agents.hooks.vocabulary.events;
    probe = "${./probe-hooks.py}";
    probe_run = "${./check-probe-hooks.sh}";
  } ./check-probe-summary.sh;
}
