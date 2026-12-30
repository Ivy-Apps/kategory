# OpenCode, as three flavors (see flavor.nix):
#
# - opencode-kategory: the base, qa and tenx profiles plus the host's local
#   slot, for a person at a terminal;
# - opencode-kategory-headless: the same plus the headless profile, for a run
#   with nobody there, such as a CI job. Its lead answers every question
#   itself, and OpenCode's question tool is off;
# - opencode-kategory-review: headless without the qa, tenx and local
#   profiles, for a PR review in CI. It never runs /qa, so it leaves out the
#   ~2.3 GiB of browser tooling. It leaves out /10x-engineer and the local
#   slot, made for a person's machine, and it ignores the reviewed repo's own
#   OpenCode config.
{
  pkgs,
  lib ? pkgs.lib,
  opencode,
  agents,
  # harness-dry-run's fake GitHub, for checks.opencode-headless's review.
  dryRunGh,
  # The pr-review workflow's resume loop, for checks.opencode-headless's
  # resume: see apps/pr-review.
  reviewLoop,
  # One trial of the reviewer eval over reviewOffline below, and the folder of
  # its pairs, for checks.reviewer-eval-trial: see apps/harness-dry-run.
  evalTrial,
  reviewerPairs,
  ...
}:

let
  mkFlavor = import ./flavor.nix {
    inherit
      pkgs
      lib
      opencode
      agents
      ;
  };

  localProfiles = [
    agents.profiles.base
    agents.profiles.qa
    agents.profiles.tenx
    agents.profiles.local
  ];

  local = mkFlavor {
    name = "opencode-kategory";
    profiles = localProfiles;
  };

  # Nobody is there to pick an answer. `run` already denies the tool in a
  # new session; this says so in the config, where the check sees it.
  headlessPermission.question = "deny";

  headless = mkFlavor {
    name = "opencode-kategory-headless";
    profiles = localProfiles ++ [ agents.profiles.headless ];
    permission = headlessPermission;
  };

  reviewFlavor = {
    name = "opencode-kategory-review";
    profiles = [
      agents.profiles.base
      agents.profiles.headless
    ];
    permission = headlessPermission;
    # The reviewed PR is untrusted input: its opencode.json or .opencode/
    # plugin would otherwise load and run with the reviewer's tools
    # (CWE-829). OpenCode then also skips the repo's AGENTS.md and CLAUDE.md;
    # the review gathers the repo's rules itself.
    env.OPENCODE_DISABLE_PROJECT_CONFIG = "1";
    # No one reverts or undoes a headless review, and a snapshot costs time
    # on each step.
    snapshots = false;
  };
  review = mkFlavor reviewFlavor;
  # The same, its gh the fake one: a review offline, in a check or an eval.
  reviewOffline = mkFlavor (reviewFlavor // { gh = dryRunGh; });

  # Every flavor this backend ships, by the attribute that exposes its package.
  # reviewOffline is for the checks and the eval, so it is not one.
  shipped = {
    kategory = local;
    kategoryHeadless = headless;
    kategoryReview = review;
  };

  # Flavor name -> its entry in `agents.manifest`.
  flavors = lib.mapAttrs' (_: flavor: lib.nameValuePair flavor.kategory.name flavor.manifest) shipped;

  captures = import ./captures.nix {
    inherit pkgs lib scriptedEnv;
    kategories = lib.mapAttrsToList (_: flavor: flavor.kategory) shipped;
    inherit (agents.manifest [ flavors ]) installed;
    inherit (agents) skills;
  };

  # What headless-prelude.sh reads, for each check that runs the review flavor
  # against the scripted model.
  scriptedEnv = {
    kategory = lib.getExe review.kategory;
    inherit ((import ./codegen/tools.nix).delegate) spawner;
    prelude = "${./headless-prelude.sh}";
    scripted_model = "${./scripted-model.py}";
  };
in
lib.mapAttrs (_: flavor: flavor.kategory) shipped
// {
  inherit flavors;
  reviewOffline = reviewOffline.kategory;
  # For `python-tests`: the opencode-kategory flavor's hook adapter.
  inherit (local) hookAdapter;

  # checks.opencode: the wrapper run offline against everything above.
  check = import ./check.nix {
    inherit pkgs lib;
    inherit (local) kategory;
    tiers = lib.mapAttrs (_: role: role.tier) agents.roles;
    inherit (local) leadRoles v2OnlyTools;
    inherit (local.profile) skills;
    # A role that may only read, rendered as the real ones are: none of them
    # is that narrow, as every one may run a shell.
    readOnlyRole =
      (local.renderRoles {
        read-only = agents.roles.reviewer // {
          name = "read-only";
          capabilities = [ "read" ];
        };
      } local.profile.instructions).read-only;
  };

  # checks.opencode-headless: the review flavor, headless without browser QA,
  # runs scripted agents to the end with nobody there, in three phases, each
  # in its own dir: a lead and a reviewer, each on its own model
  # (check-headless.sh), then a strict review over a fake PR whose spawns the
  # spawner starts, one reviewer hung and one failed
  # (check-headless-review.sh), then a pr-review handed over for context and
  # resumed by the workflow's loop in a fresh session (check-headless-resume.sh).
  checkHeadless =
    pkgs.runCommand "opencode-headless-check"
      {
        nativeBuildInputs = [
          # For the review's report, as its run read the PR.
          dryRunGh
          pkgs.git
          pkgs.jq
          pkgs.python3
        ];
        env = scriptedEnv // {
          plugin = "${review.kategory.configDir}/plugin/kategory.js";
          hook_manifest = review.hookAdapter.manifest;
          review_kategory = lib.getExe reviewOffline.kategory;
          state = lib.getExe agents.state;
          review_loop = lib.getExe reviewLoop;
        };
      }
      ''
        mkdir lead review resume
        (cd lead && bash ${./check-headless.sh})
        (cd review && bash ${./check-headless-review.sh})
        (cd resume && bash ${./check-headless-resume.sh})
        touch "$out"
      '';

  # checks.reviewer-eval-trial: one trial of the reviewer eval, from its seed to
  # its grade, over the scripted model: see check-eval-trial.sh.
  checkEvalTrial =
    pkgs.runCommand "reviewer-eval-trial-check"
      {
        nativeBuildInputs = [
          pkgs.git
          pkgs.jq
          pkgs.python3
        ];
        env = scriptedEnv // {
          # By path: on PATH its name would reach the agents.
          eval_trial = lib.getExe evalTrial;
          pairs = reviewerPairs;
          harness_eval = agents.state.harnessEval;
        };
      }
      ''
        bash ${./check-eval-trial.sh}
        touch "$out"
      '';

  # checks.probe-opencode-hooks: the pinned OpenCode's hook contract, offline
  # against the scripted model, as checks.probe-agents-hooks is Claude Code's:
  # see probe-hooks.py. Its output is its summary line. The run is a script of
  # its own (check-probe-hooks.sh): the prelude's `fail` exits it, and set -e
  # holds there, as it would not in the `if`.
  checkProbeHooks =
    pkgs.runCommand "probe-opencode-hooks"
      {
        nativeBuildInputs = [
          pkgs.jq
          pkgs.python3
        ];
        env = scriptedEnv // {
          events = builtins.toJSON agents.hooks.vocabulary.events;
          probe = "${./probe-hooks.py}";
        };
      }
      ''
        summary="probe-agents-hooks: opencode ${opencode.version}"
        if bash ${./check-probe-hooks.sh}; then
          echo "$summary PASS" | tee "$out"
        else
          echo "$summary FAIL"
          exit 1
        fi
      '';

  # For apps/agent-context's delivery check, which compares what each agent
  # receives with what we built:
  # - `captures`: what every role, lead and skill of each flavor receives, one
  #   JSON file each, captured from the real OpenCode offline: see captures.nix;
  # - `records`: the committed record of OpenCode's own text in them, one
  #   <flavor>.lock per captured flavor;
  # - `expected`: where a flavor may differ from the manifest.
  delivery = {
    inherit captures;
    records = ./records;
    expected = {
      # The skills the model may not load: `run` expands no typed /skill, so
      # OpenCode cannot start them with nobody there.
      inherit (captures) notCaptured;
      # Every captured name receives exactly what is installed for it.
      deviations = { };
    };
  };

  # checks.opencode-review-closure: the review flavor's closure holds no browser
  # QA, and its config holds none of the tenx profile's skills. Its output
  # links the wrapper, so Nix fails the build when anything it reaches is one
  # of the disallowed requisites.
  checkReviewClosure =
    pkgs.runCommand "opencode-review-closure"
      {
        disallowedRequisites = agents.profiles.qa.runtime ++ [
          pkgs.playwright-test
          pkgs.ffmpeg-headless
        ];
      }
      ''
        for skill in ${lib.escapeShellArgs agents.profiles.tenx.skills}; do
          if test -e ${review.kategory.configDir}/skills/"$skill"; then
            echo "review flavor ships tenx skill $skill"
            exit 1
          fi
        done
        ln -s ${review.kategory} "$out"
      '';
}
