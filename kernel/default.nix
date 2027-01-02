# The kernel of the agent flows (#351, plan #360): the Haskell `state` and
# `state-hook`, built with this repo's own haskellPackages so the cache guard
# sees no second GHC. Why Haskell: docs/adr/0018-category-model-haskell-state.md.
#
# The result is the installed command: both binaries wrapped with the step
# table, on PATH beside `ctx`, and the upgrader's `upgrader-detect` and
# `upgrader-scrub`.
# `passthru.hooks` is the hook module the base profile lists (hooks.nix);
# `passthru.tooling` its dev shell, runners and checks (tools/haskell).
#
# Hand-written in cabal2nix's shape rather than callCabal2nix, which imports from
# a derivation, off on hosts and in CI (ADR 0009). So every dependency in
# kategory.cabal is named here too: one missing fails the build at once. The test
# suites compile in one build of `tooling`, and its `tests` run the unit and
# e2e ones, the `haskell-tests` and `haskell-e2e` checks: the binaries the
# wrapper installs skip them, so a profile never waits on them.
# `steps` is the flows' step table as JSON (frontend/flows), which the
# suite holds equal to the kernel's steps. `roles` is each role's family as
# JSON (frontend/roles), baked into the wrapper as the table is, so a
# hook, a sandbox or a bare `env -i state` reads it with no caller's help.
# `vocabulary` is the hook contract's names (frontend/hooks/vocabulary.json),
# which the suite holds the hook's enums to. `stall.json` is how long a run may
# log no event before its stall report names it and a sleeper wakes its lead:
# the suite holds the kernel's `stallAfter` equal to it, and `passthru.stall`
# hands it to the wake hook.
{
  pkgs,
  # tools/haskell: the dev shell, runners and lint check.
  haskell,
  steps,
  roles,
  vocabulary,
  # hooks/context.json, the context limits the context guard reads too:
  # AGENT_CONTEXT_LIMITS's default, so a session's own value overrides both.
  contextLimits,
  # frontend/ctx: the branch diff a review gathers.
  ctx,
  # skills/custom/upgrader: the suite holds each detector stack to its
  # reference table there, and each table to its stack.
  upgraderSkill,
  # skills/custom/chief: the suite runs each `state sql` line of its files and
  # holds a roadmap start's rule lines to them.
  chiefSkill,
}:
let
  inherit (pkgs) lib;
  # What the suites read from the environment, under the nix checks, the cabal
  # runners and the ghcid session alike: the e2e suite runs the executables.
  testEnv = {
    env = {
      STATE_STEPS = steps;
      STATE_ROLES = roles;
      HOOK_VOCABULARY = vocabulary;
      STATE_STALL = ./stall.json;
      # Not AGENT_CONTEXT_LIMITS: that would set limits in every spec.
      SHIPPED_CONTEXT_LIMITS = contextLimits;
      UPGRADER_SKILL = upgraderSkill;
      CHIEF_SKILL = chiefSkill;
    };
    bins = {
      STATE_BIN = "state";
      STATE_HOOK_BIN = "state-hook";
      POSTER_BIN = "poster";
      UPGRADER_DETECT_BIN = "upgrader-detect";
      UPGRADER_SCRUB_BIN = "upgrader-scrub";
      ADR_CHECK_BIN = "adr-check";
      HARNESS_EVAL_BIN = "harness-eval";
      RELAY_BIN = "claude-kategory-relay";
      FACTORY_BIN = "kategory-factory";
      RULES_CHECK_BIN = "rules-check";
    };
  };
  # hspec-hedgehog seeds Hedgehog from hspec's seed: a fixed one makes a red
  # property replay the same on every machine.
  testFlags = [ "--seed=351" ];
  # What `pattern` captures first on each line of kategory.cabal that it matches: a
  # component added there joins the repl, ghcid and the runners at once. A
  # library left out is compiled, not loaded, and ghcid stops on it.
  cabalNames =
    pattern:
    lib.concatMap (line: lib.take 1 (lib.defaultTo [ ] (builtins.match pattern line))) (
      lib.splitString "\n" (builtins.readFile ./kategory.cabal)
    );
  libraries = cabalNames "library ([a-z][a-z0-9-]*) *";
  # The folders with unit specs, as `facts-gaps`: each has a suite `<name>-test`.
  # `unit-test` runs them all.
  specFolders = lib.remove "unit" (cabalNames "test-suite ([a-z][a-z0-9-]*)-test *");
  # The top folders that hold the installed code, beside its testlibs and specs.
  codeDirs = [
    "app"
    "run"
    "engine"
    "shared"
    "features"
  ];
  # Haskell source dirs, for the src fileset and mkPackage's linters and ghcid.
  sourceDirs = codeDirs ++ [
    "test"
    "testlib"
    "e2e"
  ];
  filesIn = dirs: lib.fileset.unions (map (dir: ./. + "/${dir}") dirs);
  # All code and its cabal file, no spec, testlib or fixture, so a test-only
  # edit does not rebuild the binaries.
  codeFiles = lib.fileset.difference (lib.fileset.union ./kategory.cabal (filesIn codeDirs)) (
    filesIn (cabalNames " *hs-source-dirs: *([a-z/]+/(testlib|tests)) *")
  );
  # The code the harness installs: `built` compiles it, and
  # `passthru.shippedCode` is what frontend/default.nix scans. The eval code and
  # the product's relay and factory are left out: an edit to them would move the harness's
  # store path, and so drop the stored probe runs. kategory.cabal still names
  # them, so an edit there does.
  shippedCode = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.difference codeFiles (filesIn [
      "features/processes/evals"
      "app/mains/harness-eval"
      "features/processes/relay"
      "features/processes/factory"
      "app/mains/relay"
      "app/mains/factory"
    ]);
  };
  # Through callPackage, not haskellPackages.mkDerivation directly:
  # justStaticExecutables overrides the `mkDerivation` argument.
  package =
    {
      mkDerivation,
      aeson,
      async,
      base,
      bytestring,
      case-insensitive,
      containers,
      cryptohash-sha256,
      direct-sqlite,
      directory,
      effectful,
      filepath,
      hedgehog,
      hspec,
      hspec-discover,
      hspec-golden,
      hspec-hedgehog,
      http-types,
      network,
      network-uri,
      optparse-applicative,
      process,
      scientific,
      sqlite-simple,
      temporary,
      text,
      time,
      transformers,
      unix,
      wai,
      warp,
      yaml,
      zlib,
    }:
    mkDerivation {
      pname = "kategory";
      version = "0.8.0";
      # fourmolu's config too, so `haskell-lint` reads the source through `src`.
      src = lib.fileset.toSource {
        root = ./.;
        fileset = lib.fileset.unions [
          ./kategory.cabal
          ./fourmolu.yaml
          (filesIn sourceDirs)
          # The goldens the specs compare against, from the package root.
          ./golden
          # PostSpec holds this schema to the kernel's constants.
          ./schema/review-report.v3.schema.json
        ];
      };
      isLibrary = true;
      isExecutable = true;
      # The private testlibs' too (hedgehog, hspec, hspec-golden,
      # hspec-hedgehog, temporary), as cabal2nix lists a sub-library's: cabal
      # configures every component, so even `built`, which compiles none of
      # them and drops the test deps, needs theirs.
      libraryHaskellDepends = [
        aeson
        async
        base
        bytestring
        case-insensitive
        containers
        cryptohash-sha256
        direct-sqlite
        directory
        effectful
        filepath
        hedgehog
        hspec
        hspec-golden
        hspec-hedgehog
        http-types
        network
        network-uri
        optparse-applicative
        process
        scientific
        sqlite-simple
        temporary
        text
        time
        transformers
        unix
        wai
        warp
        yaml
        zlib
      ];
      executableHaskellDepends = [
        base
        bytestring
        directory
        filepath
        optparse-applicative
        text
        transformers
      ];
      testHaskellDepends = [
        aeson
        base
        bytestring
        containers
        directory
        effectful
        filepath
        hspec
        network
        process
        sqlite-simple
        temporary
        text
      ];
      # git for the e2e specs' temp repos (App.E2E.Harness), ctx for the
      # review's diff on them (App.E2E.Effects.CtxSpec), gitleaks for upgrader-scrub's
      # (App.E2E.Upgrader.E2ESpec).
      testToolDepends = [
        hspec-discover
        pkgs.git
        ctx
        pkgs.gitleaks
      ];
      # doCheck stays on for the dev shell and `tooling`'s test build; `built`
      # drops it.
      license = lib.licenses.mit;
      mainProgram = "state";
    };
  unwrapped = pkgs.haskellPackages.callPackage package { };
  # Only the executables `bins` and the libraries they link, no testlib.
  buildBins =
    src: bins:
    lib.pipe unwrapped [
      (pkgs.haskell.lib.compose.overrideSrc { inherit src; })
      pkgs.haskell.lib.compose.dontCheck
      (pkgs.haskell.lib.compose.setBuildTargets (map (bin: "exe:${bin}") bins))
      pkgs.haskell.lib.compose.justStaticExecutables
    ];
  built = buildBins shippedCode (stateBins ++ upgraderBins ++ checkBins);
  # Apart from `built`, which the wrappers point at, so the harness closure
  # never holds them.
  allCode = lib.fileset.toSource {
    root = ./.;
    fileset = codeFiles;
  };
  evalBuilt = buildBins allCode evalBins;
  relayBuilt = buildBins allCode relayBins;
  factoryBuilt = buildBins allCode factoryBins;
  # Apart from `built` too: `just architecture` runs it after each edit, and it
  # needs none of the kernel's other code.
  rulesCheckBuilt = buildBins (lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.union ./kategory.cabal (filesIn [
      "app/checks"
      "app/mains/rules-check"
    ]);
  }) rulesCheckBins;
  # They run the session's own git, gh and ctx, the ones the agent already
  # works with: the gh on PATH is the one logged in, so these only fill in
  # for none.
  fallbackPath = lib.makeBinPath [
    pkgs.gh
    pkgs.git
    ctx
  ];
  # The kernel's own commands, which read the step table and the roles.
  stateBins = [
    "state"
    "state-hook"
    "poster"
  ];
  # The upgrader's (`App.Upgrader.Shell`): they read a repo, not a run, so
  # they get none of the kernel's STATE_* environment. The pinned gitleaks
  # comes first on their PATH: App.Upgrader.Tools reads its report's columns,
  # which another version may count differently.
  upgraderBins = [
    "upgrader-detect"
    "upgrader-scrub"
  ];
  # Built for this repo's `adr-refs` check only, never wrapped into $out/bin,
  # so no profile's PATH has it.
  checkBins = [ "adr-check" ];
  # For the architecture rules alone (`passthru.rulesCheck`).
  rulesCheckBins = [ "rules-check" ];
  # For the eval runner alone (`passthru.harnessEval`).
  evalBins = [ "harness-eval" ];
  # For the product's plugin alone (`passthru.relay`).
  relayBins = [ "claude-kategory-relay" ];
  # For the product's factory alone (`passthru.factory`).
  factoryBins = [ "kategory-factory" ];
in
pkgs.runCommand "state"
  {
    nativeBuildInputs = [ pkgs.makeWrapper ];
    meta.mainProgram = "state";
    passthru = {
      hooks = ./hooks.nix;
      stall = ./stall.json;
      # The function itself: Deslop cannot follow an import of an attribute.
      rendered = import ./rendered.nix;
      reviewGoldens = ./golden/review;
      inherit shippedCode;
      # What `kernel-free-tools` in flake.nix keeps out of its programs.
      kernelBuild = built;
      adrCheck = lib.getExe' built "adr-check";
      rulesCheck = lib.getExe' rulesCheckBuilt "rules-check";
      harnessEval = lib.getExe' evalBuilt "harness-eval";
      relay = lib.getExe' relayBuilt "claude-kategory-relay";
      factory = lib.getExe' factoryBuilt "kategory-factory";
      # The same as a package, for the flake's `harness-eval`.
      evalPackage = evalBuilt;
      # The dev shell, runners and checks (tools/haskell). Not `dev`:
      # stdenv takes a dependency's `dev` attribute as its dev output.
      tooling = haskell.mkPackage {
        name = "kernel";
        package = unwrapped;
        root = ./.;
        inherit sourceDirs;
        components = {
          inherit libraries;
          # runner call -> cabal suite. `test` is the unit suite: the quick
          # runners and the repl's first unit (its Main.spec) use it.
          testSuites = {
            test = "unit-test";
            e2e = "state-e2e";
          };
          # Each folder's runner kernel-test-<name>.
          unitSuites = lib.genAttrs specFolders (folder: "${folder}-test");
          executables =
            stateBins ++ upgraderBins ++ checkBins ++ rulesCheckBins ++ evalBins ++ relayBins ++ factoryBins;
        };
        inherit testEnv testFlags;
      };
    };
  }
  ''
    mkdir -p "$out/bin"
    for bin in ${lib.escapeShellArgs stateBins}; do
      makeWrapper "${built}/bin/$bin" "$out/bin/$bin" \
        --set STATE_STEPS ${steps} \
        --set STATE_ROLES ${roles} \
        --set STATE_APPROVER_FILE /etc/kategory/approver \
        --set-default AGENT_CONTEXT_LIMITS ${contextLimits} \
        --suffix PATH : ${fallbackPath}
    done
    for bin in ${lib.escapeShellArgs upgraderBins}; do
      makeWrapper "${built}/bin/$bin" "$out/bin/$bin" \
        --prefix PATH : ${lib.makeBinPath [ pkgs.gitleaks ]} \
        --suffix PATH : ${fallbackPath}
    done
  ''
