# The kernel of the agent flows (#351, plan #360): the Haskell `state` and
# `state-hook`, built with this repo's own haskellPackages so the cache guard
# sees no second GHC. Why Haskell: docs/adr/0018-category-model-haskell-state.md.
#
# The result is the installed command: both binaries wrapped with the step
# table, on PATH beside `ctx`, and the upgrader's `upgrader-detect` and
# `upgrader-scrub`.
# `passthru.hooks` is the hook module the base profile lists (hooks.nix);
# `passthru.tooling` its dev shell, runners and checks (programs/haskell).
#
# Hand-written in cabal2nix's shape rather than callCabal2nix, which imports from
# a derivation, off on hosts and in CI (ADR 0009). So every dependency in
# kategory.cabal is named here too: one missing fails the build at once. The test
# suites compile in one build of `tooling`, and its `tests` run the unit and
# e2e ones, the `haskell-tests` and `haskell-e2e` checks: the binaries the
# wrapper installs skip them, so a profile never waits on them.
# `steps` is the flows' step table as JSON (programs/agents/flows), which the
# suite holds equal to the kernel's steps. `roles` is each role's family as
# JSON (programs/agents/roles), baked into the wrapper as the table is, so a
# hook, a sandbox or a bare `env -i state` reads it with no caller's help.
# `vocabulary` is the hook contract's names (programs/agents/hooks/vocabulary.json),
# which the suite holds the hook's enums to. `stall.json` is how long a run may
# log no event before its stall report names it and a sleeper wakes its lead:
# the suite holds the kernel's `stallAfter` equal to it, and `passthru.stall`
# hands it to the wake hook.
{
  pkgs,
  # programs/haskell: the dev shell, runners and lint check.
  haskell,
  steps,
  roles,
  vocabulary,
  # hooks/context.json, the context limits the context guard reads too:
  # AGENT_CONTEXT_LIMITS's default, so a session's own value overrides both.
  contextLimits,
  # programs/agents/ctx: the branch diff a review gathers.
  ctx,
  # skills/custom/upgrader: the suite holds each detector stack to its
  # reference table there, and each table to its stack.
  upgraderSkill,
  # skills/custom/chief: the suite runs each `state sql` line of its files.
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
    };
  };
  # hspec-hedgehog seeds Hedgehog from hspec's seed: a fixed one makes a red
  # property replay the same on every machine.
  testFlags = [ "--seed=351" ];
  # The `library <name>` stanzas of kategory.cabal, read here rather than
  # listed, so a library added there joins the repl and ghcid at once: one left
  # out is compiled, not loaded, and ghcid stops on it.
  libraries = lib.concatMap (
    line: lib.defaultTo [ ] (builtins.match "library ([a-z][a-z0-9-]*) *" line)
  ) (lib.splitString "\n" (builtins.readFile ./kategory.cabal));
  # The features: every library but the shared `testlib` and each feature's
  # `<feature>-testlib`. A feature's name is its source dir, and its specs'
  # dir is `test/<feature>`, as ArchitectureSpec holds.
  features = lib.filter (
    library: library != "testlib" && !lib.hasSuffix "-testlib" library
  ) libraries;
  # The dirs of the installed code, no spec or testlib: what `built` compiles
  # and, as `passthru.codeDirs`, what programs/agents/default.nix reads.
  codeDirs = [ "app" ] ++ features;
  # Haskell source dirs, for the src fileset and mkPackage's linters and ghcid.
  # The others are kept in step by hand with kategory.cabal.
  sourceDirs =
    codeDirs
    ++ map (feature: "test/${feature}") features
    ++ [
      "test/main"
      "testlib"
      "e2e"
    ];
  # The cabal file, `dirs` and `files`: a build reruns only when one changes.
  sourceOf =
    dirs: files:
    lib.fileset.toSource {
      root = ./.;
      fileset = lib.fileset.unions ([ ./kategory.cabal ] ++ files ++ map (dir: ./. + "/${dir}") dirs);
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
      zlib,
    }:
    mkDerivation {
      pname = "kategory";
      version = "0.8.0";
      # fourmolu's config too, so `haskell-lint` reads the source through `src`.
      src = sourceOf sourceDirs [
        ./fourmolu.yaml
        # The goldens the specs compare against, from the package root.
        ./test/golden
        # PostSpec holds this schema to the kernel's constants.
        ./schema/review-report.v3.schema.json
      ];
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
        zlib
      ];
      executableHaskellDepends = [
        base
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
      # git for the e2e specs' temp repos (State.E2E.Harness), ctx for the
      # review's diff on them (Effects.CtxSpec), gitleaks for upgrader-scrub's
      # (Upgrader.E2ESpec).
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
  # The executables the wrapper installs and the libraries they link, no testlib.
  # Its source holds no spec either, so a test-only edit does not rebuild it.
  built = lib.pipe unwrapped [
    (pkgs.haskell.lib.compose.overrideSrc { src = sourceOf codeDirs [ ]; })
    pkgs.haskell.lib.compose.dontCheck
    (pkgs.haskell.lib.compose.setBuildTargets (
      map (bin: "exe:${bin}") (stateBins ++ upgraderBins ++ checkBins)
    ))
    pkgs.haskell.lib.compose.justStaticExecutables
  ];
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
  # The upgrader's (library `upgrader`): they read a repo, not a run, so
  # they get none of the kernel's STATE_* environment. The pinned gitleaks
  # comes first on their PATH: Upgrader.Scrub.Gitleaks reads its report's
  # columns, which another version may count differently.
  upgraderBins = [
    "upgrader-detect"
    "upgrader-scrub"
  ];
  # Built for a flake check only (`adr-refs`), never wrapped into $out/bin,
  # so no profile's PATH has them.
  checkBins = [ "adr-check" ];
in
pkgs.runCommand "state"
  {
    nativeBuildInputs = [ pkgs.makeWrapper ];
    meta.mainProgram = "state";
    passthru = {
      hooks = ./hooks.nix;
      stall = ./stall.json;
      inherit codeDirs;
      adrCheck = lib.getExe' built "adr-check";
      # The dev shell, runners and checks (programs/haskell). Not `dev`:
      # stdenv takes a dependency's `dev` attribute as its dev output.
      tooling = haskell.mkPackage {
        name = "kernel";
        package = unwrapped;
        dir = "programs/agents/kernel";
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
          # Each feature's `<feature>-test`, ArchitectureSpec holds one per
          # feature: its runner kernel-test-<feature>.
          unitSuites = lib.genAttrs features (feature: "${feature}-test");
          executables = stateBins ++ upgraderBins ++ checkBins;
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
