{
  description = "Kategory: the agent harness";

  inputs = {
    # Tracks the *darwin* channel branch, not nixos-26.05. Both fast-forward
    # along release-26.05, but different Hydra jobsets advance them: the
    # NixOS/Linux one advances nixos-26.05, the darwin one advances
    # nixpkgs-26.05-darwin. A rev on nixos-26.05 is only guaranteed to have
    # *Linux* binaries in cache.nixos.org; darwin coverage is incidental, and a
    # miss means building Swift and .NET from source for hours.
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-26.05-darwin";
    # Intentionally NOT following nixpkgs: llm-agents tracks nixpkgs-unstable
    # so we always get the latest claude-code release. flake.lock pins the rev.
    # Only Claude Code comes from this input.
    llm-agents.url = "github:numtide/llm-agents.nix";
    # The same flake at its own rev, for OpenCode alone, so a Claude Code bump
    # never moves OpenCode: an OpenCode bump can break its plugin and
    # pr-review. No follows, for the reason above.
    llm-agents-opencode.url = "github:numtide/llm-agents.nix";
    # The same flake once more, for Google's Antigravity CLI alone, so neither
    # bump above moves it, nor it them. No follows, for the reason above.
    llm-agents-antigravity.url = "github:numtide/llm-agents.nix";
    # Deslop, the architecture linter `just check` runs. Its own flake packages
    # the prebuilt release binaries. See
    # docs/adr/0008-deslop-enforces-the-architecture.md.
    deslop = {
      url = "github:Ivy-Apps/deslop";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Only the `<service>-module` check uses it, to evaluate the
    # homeModules; the modules themselves never see it.
    home-manager = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    { self, ... }@inputs:
    let
      lib = import ./lib { inherit inputs; };
      # A Haskell app, its tooling in `passthru.tooling`.
      haskellApp =
        app: pkgs:
        app {
          inherit pkgs;
          haskell = import ./tools/haskell { inherit pkgs; };
        };
      # Its example and the check of docs/ologs are in `passthru` too.
      ologOf = haskellApp (
        args:
        import ./apps/olog (
          args
          // {
            ologs = builtins.mapAttrs (slug: _: ./docs/ologs + "/${slug}") (builtins.readDir ./docs/ologs);
          }
        )
      );
      agentContextOf = haskellApp (import ./apps/agent-context);
      # `same-kernel` (apps/same-kernel), which also takes `state`. Linux only.
      sameKernelOf =
        pkgs:
        import ./apps/same-kernel {
          inherit pkgs;
          haskell = import ./tools/haskell { inherit pkgs; };
          inherit
            (import ./adapters/agents.nix {
              inherit inputs pkgs;
              root = self;
            })
            state
            ;
        };
    in
    {
      # The adapters for another flake, such as a host config:
      # `kategory.lib.claude-code { inherit pkgs; secrets = ...; }` returns what
      # adapters/claude-code.nix returns. The caller passes its own `pkgs`
      # (with allowUnfree, for Claude Code) and the adapter's optional
      # arguments; `inputs` and `root` are this flake's.
      lib =
        let
          ours =
            args:
            args
            // {
              inherit inputs;
              root = self;
            };
        in
        {
          agents = args: import ./adapters/agents.nix (ours args);
          claude-code = args: import ./adapters/claude-code.nix (ours args);
          opencode = args: import ./adapters/opencode.nix (ours args);
          antigravity = args: import ./adapters/antigravity.nix (ours args);
          harness-dry-run = args: import ./adapters/harness-dry-run.nix (ours args);
        };

      # `services.state-listener.enable = true` keeps `state listener` running
      # as the systemd user unit `state-listener.service` (Linux only).
      homeModules.state-listener = import ./adapters/state-listener.nix { root = self; };

      # `nix fmt` - treefmt, the one door to every formatter.
      formatter = lib.forAllSystems (pkgs: (import ./tools/tech-checks { inherit pkgs; }).formatter);

      # `nix flake check` validates every installed SKILL.md - frontmatter
      # present, name matches the directory, description within the Agent Skills
      # limit - the Claude Code MCP catalog logic and the Playwright environment.
      # The `<tech>-<kind>` checks at the end are the groups `just tech <tech>`
      # builds, each with no host evaluation; `just tech rest` builds all the
      # others but `eval-wall`. CI builds each check once on x86_64-linux (`tech`), and the set
      # on aarch64-linux on main (`arm`).
      checks = lib.forAllSystems (
        pkgs:
        let
          ours = self.packages.${pkgs.stdenv.hostPlatform.system};
          inherit
            (import ./adapters/agents.nix {
              inherit inputs pkgs;
              root = self;
            })
            state
            skills
            ;
          # A homeModule's generated systemd user unit (lib/unit-check.nix).
          unitCheck =
            args:
            import ./lib/unit-check.nix (
              {
                inherit pkgs;
                darwinPkgs = inputs.nixpkgs.legacyPackages.aarch64-darwin;
                inherit (inputs.home-manager.lib) homeManagerConfiguration;
              }
              // args
            );
        in
        {
          agents =
            (import ./adapters/agents.nix {
              inherit inputs pkgs;
              root = self;
            }).check;

          # What each agent is given, against the committed
          # apps/agent-context/contexts.lock. On every system: it needs no
          # client's package. Whether it arrives is for the
          # `<client>-delivery` checks, below.
          agent-context =
            (import ./adapters/agent-context.nix {
              inherit inputs pkgs;
              root = self;
            }).lock;

          # The ~/.claude.json MCP structure and the secret file guard, against
          # synthetic servers and secret paths.
          claude-code = (self.lib.claude-code { inherit pkgs; }).checkUnit;

          # The real Claude Code configuration: no catalog skill hidden, and
          # every measured size under its committed ceiling.
          claude-config =
            (import ./adapters/claude-code.nix {
              inherit inputs pkgs;
              root = self;
            }).check;

          # That the Playwright environment given to agent sessions resolves
          # `require('playwright')` from an empty directory and finds Chromium,
          # which on Linux it also launches headless.
          playwright = (import ./apps/playwright { inherit pkgs; }).check;

          # That every olog in docs/ologs draws, and that its saved olog.svg is
          # that drawing.
          ologs = (ologOf pkgs).saved;

          # The config folders for Google's Antigravity CLI. On every system: it
          # needs no agy.
          antigravity-config =
            (import ./adapters/antigravity.nix {
              inherit inputs pkgs;
              root = self;
            }).checkConfig;

          # Spell check. Pinned to the locked nixpkgs deliberately: typos' dictionary
          # is its product and grows with every release, so a floating version could
          # turn CI red with no change to this repo. Sees only the committed
          # `.typos.toml`, never the private global allowlist.
          typos = (import ./tools/typos { inherit pkgs; }).mkCheck self;

          # That pr-review.yml and reviewer-eval.yml each list the public caches
          # of lib/caches.nix in their top-level env NIX_CONFIG, and nowhere
          # else: Nix reads NIX_CONFIG last, so `cachix use` (cachix#413) cannot
          # wipe them. Lines other than these two are the workflow's own.
          cache-guard-substituters =
            let
              public = builtins.attrValues (import ./lib/caches.nix).public;
              expected = ''
                extra-substituters = ${toString (map (c: c.url) public)}
                extra-trusted-public-keys = ${toString (map (c: c.key) public)}'';
            in
            pkgs.runCommand "cache-guard-substituters"
              {
                nativeBuildInputs = [ pkgs.yq-go ];
                inherit expected;
              }
              ''
                for workflow in ${./.github/workflows/pr-review.yml} ${./.github/workflows/reviewer-eval.yml}; do
                  bash -euo pipefail ${./lib/cache-guard-substituters.sh} "$workflow"
                done
                touch "$out"
              '';

          # That the harness vision loads wherever the logic ladder does: its
          # rule is a symlink to VISION.md, VISION.md's `paths:` hold every
          # path of the ladder's rule, and it fits the 40,000-character rule
          # cap (bytes, a stricter bound). Whether a rule loads at all no build
          # can prove: that took a recorded probe (#609).
          agents-vision = pkgs.runCommand "agents-vision" { nativeBuildInputs = [ pkgs.yq-go ]; } ''
            rules=${self}/.claude/rules vision=../../frontend/VISION.md
            [ "$(readlink "$rules/agents-vision.md")" = "$vision" ] || { echo "ERROR: .claude/rules/agents-vision.md is not a symlink to $vision" >&2; exit 1; }
            vision=$rules/$vision
            # Plain assignments, not `<(...)`: there a failing yq is swallowed.
            ladder=$(yq --front-matter=extract '.paths[]' "$rules/agents-logic-ladder.md" | sort)
            ours=$(yq --front-matter=extract '.paths[]' "$vision" | sort)
            [ -n "$ladder" ] || { echo "ERROR: the logic ladder's rule has no paths:" >&2; exit 1; }
            missing=$(comm -23 <(echo "$ladder") <(echo "$ours"))
            [ -z "$missing" ] || { echo "ERROR: VISION.md's paths: lack the logic ladder's: $missing" >&2; exit 1; }
            [ "$(wc -c < "$vision")" -lt 40000 ] || { echo "ERROR: VISION.md is over the 40,000-character rule cap" >&2; exit 1; }
            touch "$out"
          '';

          # That chief's vision loads for work on chief, and never for chief at
          # work: its rule is a symlink to it, and the installed skill neither
          # holds nor names it. And that every rule can load: each glob of its
          # `paths:` matches a file.
          chief-vision = pkgs.runCommand "chief-vision" { nativeBuildInputs = [ pkgs.yq-go ]; } ''
            cd ${self}
            rule=.claude/rules/chief-vision.md vision=../../frontend/skills/custom/chief/VISION.md
            [ "$(readlink "$rule")" = "$vision" ] || { echo "ERROR: $rule is not a symlink to $vision" >&2; exit 1; }
            bash -euo pipefail ${./lib/rule-paths.sh} .claude/rules/*.md
            skill=${skills.all.chief}
            [ -f "$skill/SKILL.md" ] || { echo "ERROR: no installed chief skill at $skill" >&2; exit 1; }
            [ ! -e "$skill/VISION.md" ] || { echo "ERROR: the installed chief skill holds VISION.md" >&2; exit 1; }
            ! grep -rn 'VISION\.md\|chief-vision' "$skill" || { echo "ERROR: the installed chief skill names its vision" >&2; exit 1; }
            touch "$out"
          '';

          # Static analysis of .github/: pinned actions, token permissions,
          # credential persistence. Offline, against `.github/zizmor.yml`.
          zizmor = import ./tools/zizmor {
            inherit pkgs;
            src = self;
          };

          # Markdown links to a missing file or #anchor fail the build.
          # --offline: local links only, so the sandbox needs no network.
          # --include-fragments: #anchor targets must exist.
          # --hidden: scan .claude/ and .github/ too.
          # cacert: lychee builds its HTTP client even offline, and that needs
          # CA certificates.
          links =
            pkgs.runCommand "links-check"
              {
                nativeBuildInputs = [
                  pkgs.lychee
                  pkgs.cacert
                ];
              }
              ''
                cd ${self}
                lychee --offline --include-fragments --hidden .
                touch "$out"
              '';

          # A reference to a missing ADR, a Status, History or supersede line
          # in an ADR, or an ADR its index lacks fails the build
          # (kernel Flows.Upgrader.Logic.Adr).
          adr-refs = pkgs.runCommand "adr-refs" { } ''
            cd ${self}
            ${state.adrCheck} .
            touch "$out"
          '';

          # That neither `just architecture`'s program nor the mutation runner
          # holds the kernel's one big build, which any kernel edit rebuilds.
          # Not closureInfo: it fails on the .drv the runner holds. It reads what
          # they refer to, not what Nix builds first: a bare `state.drvPath` in
          # the runner passes.
          kernel-free-tools =
            pkgs.runCommand "kernel-free-tools" { disallowedRequisites = [ state.kernelBuild ]; }
              ''
                mkdir "$out"
                ln -s ${state.rulesCheck} "$out/rules-check"
                ln -s ${ours.mutation} "$out/mutation"
              '';

          # That the installed `state` names the approver's file itself, over a
          # caller's own: else an agent names who approves its merges. The
          # wrapper runs with its last word, `exec`, replaced by a print.
          state-approver = pkgs.runCommand "state-approver" { } ''
            exec() { printf '%s' "$STATE_APPROVER_FILE"; }
            named=$(STATE_APPROVER_FILE=/tmp/own; export STATE_APPROVER_FILE; source ${state}/bin/state)
            [ "$named" = /etc/kategory/approver ] || { echo "ERROR: state reads its approver from: $named" >&2; exit 1; }
            touch "$out"
          '';
        }
        # claude-kategory builds and guards both logins: see
        # kategory/check.nix. Where `llm-agents` has a Claude Code.
        // pkgs.lib.optionalAttrs (self.packages.${pkgs.stdenv.hostPlatform.system} ? claude-kategory) {
          kategory = (self.lib.claude-code { inherit pkgs; }).checkKategory;
          # harness-dry-run-harness's own PATH finds the fake gh first.
          harness-dry-run =
            (import ./adapters/harness-dry-run.nix {
              inherit inputs pkgs;
              root = self;
            }).check;
          # Each `lib` function evaluates with this flake's pkgs and builds
          # the same derivation as the package it overlaps. Each `profiles`
          # slot reaches exactly its flavors of each client.
          flake-lib =
            let
              inherit (pkgs) lib;
              packages = self.packages.${pkgs.stdenv.hostPlatform.system};
              same = a: b: a.drvPath == b.drvPath;
              agents = self.lib.agents { inherit pkgs; };
              # A host's profile, built with the exported mkProfile,
              # mkInstructions and mkFragment.
              probe = agents.mkProfile {
                skills = [ "android" ];
                instructions = agents.mkInstructions {
                  forLead = [
                    (agents.mkFragment {
                      layer = "context";
                      file = builtins.toFile "probe.md" "A host's lead prose.\n";
                    })
                  ];
                };
              };
              # Every flavor of each client, by binary name.
              flavors =
                profiles:
                let
                  claude = self.lib.claude-code { inherit pkgs profiles; };
                  opencode = self.lib.opencode { inherit pkgs profiles; };
                  antigravity = self.lib.antigravity { inherit pkgs profiles; };
                in
                lib.listToAttrs (map (flavor: lib.nameValuePair flavor.name flavor) claude.packages)
                // {
                  claude-factory = claude.factory.wrapper;
                  claude-kategory = claude.kategory;
                  opencode-kategory = opencode.kategory;
                  opencode-kategory-headless = opencode.kategoryHeadless;
                  opencode-kategory-review = opencode.kategoryReview;
                  antigravity-kategory = antigravity.kategory;
                  antigravity-kategory-headless = antigravity.kategoryHeadless;
                  antigravity-kategory-review = antigravity.kategoryReview;
                };
              default = flavors { };
              changed =
                profiles:
                lib.attrNames (lib.filterAttrs (name: flavor: !same flavor default.${name}) (flavors profiles));
              # The flavors each slot reaches.
              slotFlavors = {
                local = [
                  "antigravity-kategory"
                  "antigravity-kategory-headless"
                  "claude"
                  "claude-all"
                  "claude-ts"
                  "claude-web-ui"
                  "opencode-kategory"
                  "opencode-kategory-headless"
                ];
                factory = [
                  "claude-factory"
                  "claude-kategory"
                ];
              };
              explicit = changed (lib.mapAttrs (_: _: [ ]) slotFlavors);
            in
            assert same agents.state packages.state;
            assert same default.claude-kategory packages.claude-kategory;
            assert same default.claude-kategory.remoteControl packages.claude-kategory-rc;
            assert same default.opencode-kategory packages.opencode-kategory;
            assert same default.antigravity-kategory packages.antigravity-kategory;
            assert same (self.lib.harness-dry-run { inherit pkgs; }).cli packages.harness-dry-run;
            assert lib.assertMsg (
              explicit == [ ]
            ) "flake-lib: empty slots passed as `profiles` change ${toString explicit}";
            assert lib.all (
              slot:
              let
                got = changed { ${slot} = [ probe ]; };
              in
              lib.assertMsg (got == slotFlavors.${slot})
                "flake-lib: a profile in `${slot}` changes ${toString got}, not exactly ${toString slotFlavors.${slot}}"
            ) (lib.attrNames slotFlavors);
            assert lib.assertMsg (
              !(builtins.tryEval (flavors { locals = [ ]; }).claude-kategory.drvPath).success
            ) "flake-lib: an unknown `profiles` key did not throw";
            pkgs.runCommand "flake-lib" { } "touch $out";
        }
        # opencode-kategory run offline against what it promises: see
        # backends/opencode/check.sh. Where `llm-agents-opencode` has an OpenCode.
        // pkgs.lib.optionalAttrs (self.packages.${pkgs.stdenv.hostPlatform.system} ? opencode-kategory) {
          opencode =
            (import ./adapters/opencode.nix {
              inherit inputs pkgs;
              root = self;
            }).check;
          # opencode-kategory-headless runs to the end with nobody there: see
          # backends/opencode/check-headless.sh.
          opencode-headless =
            (import ./adapters/opencode.nix {
              inherit inputs pkgs;
              root = self;
            }).checkHeadless;
          # opencode-kategory-review reaches no browser QA: see
          # backends/opencode/default.nix.
          opencode-review-closure =
            (import ./adapters/opencode.nix {
              inherit inputs pkgs;
              root = self;
            }).checkReviewClosure;
        }
        # The pinned OpenCode offline against a scripted model: its hook
        # contract, see backends/opencode/probe-hooks.py, and what it sends for
        # every agent, see apps/agent-context/delivery.nix. Linux only, as
        # their Claude Code twins.
        //
          pkgs.lib.optionalAttrs
            (pkgs.stdenv.isLinux && self.packages.${pkgs.stdenv.hostPlatform.system} ? opencode-kategory)
            {
              probe-opencode-hooks =
                (import ./adapters/opencode.nix {
                  inherit inputs pkgs;
                  root = self;
                }).checkProbeHooks;
              # One trial of the reviewer eval, seed to grade, with no paid
              # model: see backends/opencode/check-eval-trial.sh.
              reviewer-eval-trial =
                (import ./adapters/opencode.nix {
                  inherit inputs pkgs;
                  root = self;
                }).checkEvalTrial;
              inherit
                (import ./adapters/agent-context.nix {
                  inherit inputs pkgs;
                  root = self;
                })
                opencode-delivery
                ;
            }
        # The pinned agy on those folders, offline: see
        # backends/antigravity/check-agy.sh. CI has no Mac: there they run by hand.
        //
          pkgs.lib.optionalAttrs
            (inputs.llm-agents-antigravity.packages.${pkgs.stdenv.hostPlatform.system} or { } ? antigravity-cli)
            (
              let
                antigravity = import ./adapters/antigravity.nix {
                  inherit inputs pkgs;
                  root = self;
                };
              in
              {
                antigravity-validate = antigravity.checkValidate;
                antigravity-launch = antigravity.checkLaunch;
                # Its hooks against a scripted model: see check-hooks.sh and
                # check-dead-hooks.sh there.
                antigravity-hooks = antigravity.checkHooks;
                antigravity-dead-hooks = antigravity.checkDeadHooks;
                # What it sends for every agent: see
                # apps/agent-context/delivery.nix.
                inherit
                  (import ./adapters/agent-context.nix {
                    inherit inputs pkgs;
                    root = self;
                  })
                  antigravity-delivery
                  ;
              }
              // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
                # The packages, started as a user does: see check-e2e.sh there.
                antigravity-e2e = antigravity.checkE2e;
                # The same in a hostile place: see check-launcher.sh there.
                antigravity-launcher = antigravity.checkLauncher;
                # Its hook contract: see probe-hooks.py there.
                probe-antigravity-hooks = antigravity.checkProbeHooks;
              }
            )
        # The /qa runtime: the wallet helper against a synthetic dApp with a
        # generated key (EIP-6963 discovery, connect, signatures that verify,
        # the key absent from the page, a receipt wait), a recording transcoded
        # to mp4 with its static lead-in trimmed, the contact sheet, and one
        # session browser shared by probe processes with redacted capture.
        # Linux only, as the Darwin sandbox cannot launch Chromium.
        // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
          qa = (import ./apps/playwright { inherit pkgs; }).checkQa;
          # The pinned Claude Code offline against a scripted model: its hook
          # contract, see backends/claude-code/hooks/contract/default.nix, and
          # what it sends for every agent, see apps/agent-context/delivery.nix.
          # Linux only, as CI is.
          probe-agents-hooks = (self.lib.claude-code { inherit pkgs; }).hookContract.check;
          # Every eval case builds its world and gets the advice it expects, with
          # no model: see apps/harness-dry-run/evals/check.sh. Linux only, as
          # harness-dry-run is.
          harness-evals = (self.lib.harness-dry-run { inherit pkgs; }).evals;
          # The real wall around an eval turn, which CI cannot build: see
          # `not_in_ci` in the Justfile.
          eval-wall = (self.lib.harness-dry-run { inherit pkgs; }).wall;
          inherit
            (import ./adapters/agent-context.nix {
              inherit inputs pkgs;
              root = self;
            })
            claude-delivery
            ;

          # The generated systemd unit of homeModules.state-listener.
          state-listener-module = unitCheck {
            module = self.homeModules.state-listener;
            service = "state-listener";
            expected = [
              "Type=exec"
              "ExecStart=${ours.state}/bin/state listener"
              "Restart=always"
              "RestartSec=5"
              "WantedBy=default.target"
            ];
          };
        }
        // (import ./tools/tech-checks { inherit pkgs; }).checks {
          root = ./.;
          # The skill whose samples test_blocks.py checks, then the TypeScript
          # files mutation-targets.toml names, which test_mutation_diff.py checks
          # exist. Read from the table so the two cannot drift. The table is
          # optional: a repo with no TypeScript has none. These are data for a
          # test, not imports, so they are strings: Deslop does not see them.
          extraFiles = map (pkgs.lib.path.append ./.) (
            [ "frontend/skills/custom/presenting/SKILL.md" ]
            ++ (
              let
                typescript = (pkgs.lib.importTOML ./mutation-targets.toml).typescript or null;
              in
              if typescript == null then
                [ ]
              else
                map (file: "${typescript.root}/${file}") (typescript.files ++ [ "package.json" ])
            )
          );
          ownSuites = [
            # Its suite runs the real binary, in checks.agent-context.
            ./apps/agent-context
          ]
          # eval-wall runs the first two, checks.antigravity-launch the last.
          # Strings, as extraFiles.
          ++ map (pkgs.lib.path.append ./.) [
            "apps/harness-dry-run/eval-wall.bats"
            "apps/harness-dry-run/wall.bats"
            "backends/antigravity/launch/launch.bats"
          ];
          # Only its hook adapter, which needs no OpenCode package: python-tests
          # runs it on every system.
          opencode = import ./adapters/opencode.nix {
            inherit inputs pkgs;
            root = self;
          };
          # The same: its hook adapter needs no agy.
          antigravity = import ./adapters/antigravity.nix {
            inherit inputs pkgs;
            root = self;
          };
          claude = import ./adapters/claude-code.nix {
            inherit pkgs inputs;
            root = self;
            # Synthetic paths, never read, so a wrapper's secret branches are in
            # the text `shell-embedded` lints.
            secrets = {
              figma-token = "/run/secrets/figma-token";
              qa-sepolia-key = "/run/secrets/qa-sepolia-key";
            };
          };
          # Off Linux only its fake gh is read, which needs no Claude Code.
          harnessDryRun = self.lib.harness-dry-run { inherit pkgs; };
          inherit (import ./apps/playwright { inherit pkgs; }) typescript;
          inherit
            (import ./adapters/agents.nix {
              inherit inputs pkgs;
              root = self;
            })
            guards
            kernelDev
            state
            ;
          ologDev = (ologOf pkgs).tooling;
          contextDev = (agentContextOf pkgs).tooling;
          sameKernelDev = (sameKernelOf pkgs).tooling;
          inherit (ours) hoogle;
        }
      );

      # The kernel's runners, such as `nix run .#kernel-quick-test`,
      # `kernel-test-<feature>` (one feature's unit suite), `kernel-lint` and
      # `kernel-accept`, olog's, `olog-<call>`, agent-context's,
      # `agent-context-<call>`, and on Linux same-kernel's,
      # `same-kernel-<call>`. The full ladder: .claude/rules/haskell.md.
      # And `rules-check`, which holds the Deslop rules and the frozen event
      # samples to their word: `just architecture` and check.yml's `guards`
      # run it.
      apps = lib.forAllSystems (
        pkgs:
        let
          inherit
            (import ./adapters/agents.nix {
              inherit inputs pkgs;
              root = self;
            })
            kernelDev
            state
            ;
        in
        kernelDev.apps
        // (ologOf pkgs).tooling.apps
        // (agentContextOf pkgs).tooling.apps
        // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux (sameKernelOf pkgs).tooling.apps
        // {
          rules-check = {
            type = "app";
            program = state.rulesCheck;
          };
        }
      );

      packages = lib.forAllSystems (
        pkgs:
        let
          inherit (pkgs.stdenv.hostPlatform) system;
          inherit
            (import ./adapters/agents.nix {
              inherit inputs pkgs;
              root = self;
            })
            kernelDev
            state
            ;
        in
        {
          # `just mutation-diff` and `just mutation` run it. Not a check: see
          # tools/mutation/default.nix.
          mutation = (import ./tools/mutation { inherit pkgs; }).runner state;
          # The engineer flow's event log, for a machine without the harness,
          # such as a CI job: `nix run "github:Ivy-Apps/kategory#state"`.
          inherit state;
          # Checks and draws ologs: `nix run .#olog -- render <dir>`, a dir
          # with olog.d2 and equations.tex.
          olog = ologOf pkgs;
          # Fingerprints and compares the texts each agent receives.
          agent-context = agentContextOf pkgs;
          # Searches the libraries our Haskell uses, by name or type:
          # `nix run .#hoogle -- "Ord k => [(k, v)] -> Map k v"`.
          hoogle = (import ./tools/haskell { inherit pkgs; }).hoogle [
            kernelDev
            (ologOf pkgs).tooling
            (agentContextOf pkgs).tooling
          ];
          # pr-review.yml's bounded resume loop over `review` sessions: see
          # apps/pr-review/review-loop.sh.
          review-loop = (import ./apps/pr-review { inherit pkgs state; }).reviewLoop;
        }
        # Proves that two builds of `state` behave alike.
        // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux { same-kernel = sameKernelOf pkgs; }
        # `just probe-agents-hooks --live` runs it, see its default.nix. Not on
        # x86_64-darwin: `llm-agents` has no package there.
        // pkgs.lib.optionalAttrs (inputs.llm-agents.packages ? ${system}) {
          probe-agents-hooks = (self.lib.claude-code { inherit pkgs; }).hookContract.runner;
          # The factory's harness in ~/.claude-kategory, for anyone with Nix:
          # `nix profile add "github:Ivy-Apps/kategory#claude-kategory"`.
          claude-kategory =
            (import ./adapters/claude-code.nix {
              inherit inputs pkgs;
              root = self;
            }).kategory;
          # The same as a Remote Control server, for work from the phone:
          # `nix run "github:Ivy-Apps/kategory#claude-kategory-rc"`.
          claude-kategory-rc = self.packages.${system}.claude-kategory.remoteControl;
          # claude-kategory with a fake gh: what `harness-dry-run` builds from
          # the checkout under test.
          harness-dry-run-harness =
            (import ./adapters/harness-dry-run.nix {
              inherit inputs pkgs;
              root = self;
            }).harness;
          # The checkout's own dry-run cli, for a flow the installed one
          # lacks: `nix run .#harness-dry-run -- <flow> <fuel>`. Its `probe
          # <flow> <fuel>` diffs the branch with main's runs, stored on this
          # machine only.
          harness-dry-run =
            (import ./adapters/harness-dry-run.nix {
              inherit inputs pkgs;
              root = self;
            }).cli;
          # The same harness in OpenCode on DeepSeek, in ~/.opencode-kategory:
          # `nix run "github:Ivy-Apps/kategory#opencode-kategory"`.
          opencode-kategory =
            (import ./adapters/opencode.nix {
              inherit inputs pkgs;
              root = self;
            }).kategory;
          # The same for a run with nobody there, such as a CI job:
          # `opencode-kategory-headless run --auto "<prompt>" </dev/null`.
          opencode-kategory-headless =
            (import ./adapters/opencode.nix {
              inherit inputs pkgs;
              root = self;
            }).kategoryHeadless;
          # The headless harness for a PR review in CI: no browser QA, and the
          # reviewed repo's own OpenCode config ignored. Its kernel, like
          # every installed one, skips the test suites: `haskell-tests` and
          # `haskell-e2e` run them.
          review =
            (import ./adapters/opencode.nix {
              inherit inputs pkgs;
              root = self;
            }).kategoryReview;
          # The `state` of `review`'s kernel, for pr-review.yml's report: the
          # same package as `state`, under the name the workflow builds.
          review-state = state;
          # Judges the reviewer eval's runs, for reviewer-eval.yml: `harness-eval
          # reviews --help`.
          harness-eval = state.evalPackage;
        }
        # The same harness in Google's Antigravity CLI, experimental, in
        # ~/.antigravity-kategory: see backends/antigravity/launch/launch.sh. Not
        # on x86_64-darwin: `llm-agents` has no agy there.
        //
          pkgs.lib.optionalAttrs (inputs.llm-agents-antigravity.packages.${system} or { } ? antigravity-cli)
            (
              let
                antigravity = self.lib.antigravity { inherit pkgs; };
              in
              {
                antigravity-kategory = antigravity.kategory;
                antigravity-kategory-headless = antigravity.kategoryHeadless;
                antigravity-kategory-review = antigravity.kategoryReview;
              }
            )
        # One trial of the reviewer eval: see apps/harness-dry-run/eval-trial.sh.
        # Linux only, as it stops its agents through /proc.
        // pkgs.lib.optionalAttrs (pkgs.stdenv.isLinux && inputs.llm-agents-opencode.packages ? ${system}) {
          eval-trial =
            (import ./adapters/opencode.nix {
              inherit inputs pkgs;
              root = self;
            }).evalTrial;
        }
      );

      devShells = lib.forAllSystems (
        pkgs:
        let
          default = import ./shells { inherit pkgs inputs vale-house; };
          inherit
            (import ./adapters/agents.nix {
              inherit inputs pkgs;
              root = self;
            })
            kernelDev
            state
            vale-house
            ;
        in
        {
          inherit default;
          # The kernel's GHC with its deps, cabal and ghcid: its quick runners'
          # session runs in it.
          kernel = kernelDev.shell;
          # olog's, likewise for its quick runners.
          olog = (ologOf pkgs).tooling.shell;
          # agent-context's, the same.
          agent-context = (agentContextOf pkgs).tooling.shell;
          # What direnv loads (.envrc): `default` plus the kernel's shell, so an
          # editor's HLS finds a matching `ghc` and cabal. CI keeps the lean
          # `default`. The Python tests' env too, for a plain `pytest`.
          dev = pkgs.mkShell (
            (import ./tools/mutation { inherit pkgs; }).testEnv state
            // {
              inputsFrom = [
                default
                kernelDev.shell
              ];
            }
          );
        }
        # same-kernel's, for its quick runners.
        // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
          same-kernel = (sameKernelOf pkgs).tooling.shell;
        }
      );
    };
}
