# `harness-dry-run <flow> <fuel>`: the checkout's harness on Haiku in a
# throwaway world, with a fake gh and a bare local remote. `harness-dry-run
# login` logs it in once; `--detach` and `wait` run one past a tool call's
# time limit. `harness-dry-run probe <flow> <fuel>` diffs the committed HEAD's
# checks with main's stored runs, running main only when none are stored.
# `harness-dry-run eval <suite>` compares its evals with main's baseline.
# Linux only, like the factory that installs it.
{
  pkgs,
  # The raw Claude Code: `login` runs it with no harness around it.
  claude-code,
  # claude-kategory, overridable: the dry run's harness is it with the fake gh.
  kategory,
  # The grader's path, as a string. For the cli and the evals check: no harness
  # has it.
  harnessEval,
}:

let
  shellCheck = import ../../tools/shell-check { inherit pkgs; };

  # The fake GitHub, stateful in $HARNESS_DRY_RUN_GH_STATE: see gh.sh.
  gh = shellCheck.writeShellApplication {
    name = "gh";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.flock
      pkgs.git
      pkgs.jq
    ];
    text = shellCheck.fragment ./gh.sh;
  };

  # kategory's harness with the fake gh in place of the real one, so hooks and
  # the kernel find it first: kategory's runtime goes ahead of the caller's PATH.
  # Its lead's sleeper sleeps 15 s, not past the stall threshold: under
  # `claude -p` a pending asyncRewake hook holds the session open, so the
  # driver's every wake would wait the whole sleep. The short sleep's check
  # finds no stall and exits 0, the session ends and the driver resumes it.
  # In a dry run the sleeper never wakes anything, so a longer one only adds
  # to every session's time. No telemetry: a session would start a listener
  # writing into the run's throwaway store, holding the port after it.
  harness = kategory.override {
    inherit gh;
    wakeSleep = 15;
    telemetry = false;
  };

  # The seconds the claude-wake a harness's settings run on Stop sleeps: its
  # `sleep_seconds=` line, from wake/default.nix's toShellVars.
  wakeSleepOf =
    target:
    ''"$(grep -oP '^sleep_seconds=\K[0-9]+' "$(jq -r '.hooks.Stop[].hooks[] | select(.asyncRewake) | .command' ${target.settingsFile})")"'';

  # The launcher a run's AGENT_RELAY names: see relay.sh. Its `state` is the
  # harness's, on the lead's PATH.
  relay = shellCheck.writeShellApplication {
    name = "harness-dry-run-relay";
    runtimeInputs = [ pkgs.coreutils ];
    text = shellCheck.fragment ./relay.sh;
  };

  # The pass checks over a run dir: see verify.sh. Its `state` is the caller's,
  # the kernel of the harness under test that wrote the store.
  verify = shellCheck.writeShellApplication {
    name = "harness-dry-run-verify";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.gawk
      pkgs.gnugrep
      pkgs.git
      pkgs.jq
    ];
    text = shellCheck.fragment ./verify.sh;
  };

  # The programs an eval turn finds in /bin behind its wall, beside the
  # harness's own runtime: see wall.sh.
  evalTools = pkgs.buildEnv {
    name = "harness-dry-run-eval-tools";
    pathsToLink = [ "/bin" ];
    paths = [
      pkgs.bash
      pkgs.coreutils
      pkgs.diffutils
      pkgs.findutils
      pkgs.gawk
      pkgs.git
      pkgs.gnugrep
      pkgs.gnused
      pkgs.sqlite
      pkgs.which
    ];
  };

  # The wall's two suites with the fragments and helpers they load, laid out as
  # in the repository. A copy, as a fileset over both folders would need the
  # repository's root, which an app may not name.
  wallSource =
    let
      suites = pkgs.lib.fileset.toSource {
        root = ./.;
        fileset = pkgs.lib.fileset.unions [
          ./drive.sh
          ./eval-wall.bats
          ./eval.sh
          ./probe-eval-test-helper.bash
          ./probe-test-helper.bash
          ./wall.bats
          ./wall.sh
        ];
      };
    in
    pkgs.runCommand "eval-wall-source" { } ''
      mkdir -p "$out/apps" "$out/tools"
      cp -r ${suites} "$out/apps/harness-dry-run"
      cp -r ${../../tools/shell-check} "$out/tools/shell-check"
    '';
in
rec {
  inherit
    gh
    harness
    relay
    verify
    ;

  # Not nix: the host's own, with its daemon and its flake settings.
  cli = shellCheck.writeShellApplication {
    name = "harness-dry-run";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.git
      pkgs.flock
      pkgs.jq
      # The probe's store: see probe-store.sh and probe.sh.
      pkgs.sqlite
      # setsid, for a detached run.
      pkgs.util-linux
      # On the world's PATH, which is this one.
      relay
      verify
    ]
    # An eval turn's wall: see wall.sh.
    ++ pkgs.lib.optionals pkgs.stdenv.isLinux [ pkgs.bubblewrap ];
    text = pkgs.lib.concatStringsSep "\n" (
      [
        (pkgs.lib.toShellVars {
          claude_bin = "${claude-code}/bin/claude";
          eval_tools = "${evalTools}";
          harness_eval = harnessEval;
        })
      ]
      ++ map shellCheck.fragment [
        ./drive.sh
        ./wall.sh
        ./eval.sh
        ./eval-suite.sh
        ./probe-store.sh
        ./probe.sh
        ./harness-dry-run.sh
      ]
    );
  };

  # One trial of the reviewer eval: see eval-trial.sh. A function, as an app may
  # not import the review and its loop: adapters/opencode.nix hands them over.
  evalTrial =
    {
      # The PR review whose gh is the fake one above.
      reviewOffline,
      reviewLoop,
      # That review's kernel.
      state,
      # The version of the OpenCode that runs that review.
      client,
    }:
    let
      model = "deepseek/deepseek-flash";
    in
    shellCheck.writeShellApplication {
      name = "eval-trial";
      runtimeInputs = [
        pkgs.coreutils
        pkgs.git
        pkgs.gnugrep
        pkgs.jq
        pkgs.sqlite
        reviewLoop
        state
      ];
      # What every trial runs on, as the run's meta.json names it.
      passthru.session = { inherit model client; };
      text = pkgs.lib.concatStringsSep "\n" [
        (pkgs.lib.toShellVars {
          seed_pair = "${./evals/reviewer/seed.sh}";
          offline_review = pkgs.lib.getExe reviewOffline;
          inherit model;
        })
        (shellCheck.fragment ./eval-trial.sh)
      ];
    };

  # The reviewer eval's pairs, for the check that grades a trial of one.
  reviewerPairs = "${./evals/reviewer}";

  # The gh that the harness's PATH finds first is the fake, its lead's sleeper
  # sleeps 15 s where the real harness's sleeps 1860 s, it exports no
  # telemetry and starts no listener, and the cli builds:
  # its shellcheck runs on its fragments joined.
  check = pkgs.runCommand "harness-dry-run-check" { nativeBuildInputs = [ pkgs.jq ]; } ''
    [ "$(PATH=${harness.runtimePath} command -v gh)" = ${pkgs.lib.getExe gh} ]
    [ ${wakeSleepOf harness} = 15 ]
    [ ${wakeSleepOf kategory} = 1860 ]
    jq -e '.env.OTEL_LOGS_EXPORTER == null and .env.CLAUDE_CODE_ENABLE_TELEMETRY == null
      and ([.hooks.SessionStart[].hooks[].command | select(endswith("/bin/state-listener-start"))] == [])' \
      ${harness.settingsFile}
    [ -x ${pkgs.lib.getExe cli} ]
    touch "$out"
  '';

  # The eval cases build their worlds and get the advice they expect, on the
  # harness's runtime with no model, and each reviewer pair's proof is red on its
  # bug and green on its twin: see evals/check.sh.
  evals =
    pkgs.runCommand "harness-evals-check"
      {
        nativeBuildInputs = [
          pkgs.gitleaks
          # What the pairs' proofs run: see evals/reviewer/check.sh.
          pkgs.gawk
          pkgs.ghc
          pkgs.python3
          pkgs.sqlite
        ];
        HARNESS_EVAL = harnessEval;
      }
      ''
        PATH=${harness.runtimePath}:$PATH bash ${./evals}/check.sh
        touch "$out"
      '';

  # What the wall around an eval turn hides: see wall.sh. Linux only. No CI job
  # builds it: see `not_in_ci` in the Justfile.
  wall =
    pkgs.runCommand "eval-wall"
      {
        nativeBuildInputs = [
          pkgs.bats
          pkgs.bubblewrap
          pkgs.jq
          # eval-wall.bats looks for a client left running with pgrep.
          pkgs.procps
          # drive.sh's make_world runs git config.
          pkgs.git
        ];
        # The bash the cli has.
        RUNTIME_SHELL = pkgs.runtimeShell;
      }
      ''
        bats --formatter tap ${wallSource}/apps/harness-dry-run/{wall,eval-wall}.bats
        touch "$out"
      '';
}
