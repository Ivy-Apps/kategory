# `agent-context`: fingerprints and compares the texts each agent receives. Its
# own cabal package, not a kernel feature: `.claude/rules/languages.md` says why.
#
# The result is the installed `agent-context`; `passthru.tooling` its dev
# shell, runners and checks (tools/haskell); `passthru.check` makes the check of
# contexts.lock (check.nix), `passthru.delivery` a client's delivery check
# (delivery.nix). Hand-written in cabal2nix's shape, as the kernel's is
# (kernel/default.nix says why): every dependency in agent-context.cabal is
# named here too.
{
  pkgs,
  # tools/haskell: the dev shell, runners and checks.
  haskell,
}:
let
  inherit (pkgs) lib;
  sourceDirs = [
    "app"
    "src"
    "test"
    "e2e"
  ];
  package =
    {
      mkDerivation,
      aeson,
      base,
      bytestring,
      containers,
      cryptohash-sha256,
      directory,
      filepath,
      hedgehog,
      hspec,
      hspec-discover,
      hspec-golden,
      hspec-hedgehog,
      optparse-applicative,
      process,
      temporary,
      text,
    }:
    mkDerivation {
      pname = "agent-context";
      version = "0.1.0";
      # fourmolu's config too, so the lint check reads it through `src`.
      src = lib.fileset.toSource {
        root = ./.;
        fileset = lib.fileset.unions (
          [
            ./agent-context.cabal
            ./fourmolu.yaml
          ]
          ++ map (dir: ./. + "/${dir}") sourceDirs
        );
      };
      isLibrary = true;
      isExecutable = true;
      libraryHaskellDepends = [
        aeson
        base
        bytestring
        containers
        cryptohash-sha256
        text
      ];
      executableHaskellDepends = [
        base
        bytestring
        containers
        directory
        filepath
        optparse-applicative
        text
      ];
      testHaskellDepends = [
        aeson
        base
        bytestring
        containers
        directory
        filepath
        hedgehog
        hspec
        hspec-golden
        hspec-hedgehog
        process
        temporary
        text
      ];
      testToolDepends = [ hspec-discover ];
      license = lib.licenses.mit;
      mainProgram = "agent-context";
    };
  # Through callPackage: justStaticExecutables overrides `mkDerivation`.
  unwrapped = pkgs.haskellPackages.callPackage package { };
  # Not `dev`: stdenv takes a dependency's `dev` attribute as its dev output.
  tooling = haskell.mkPackage {
    name = "agent-context";
    package = unwrapped;
    root = ./.;
    inherit sourceDirs;
    components = {
      libraries = [ "agent-context" ];
      testSuites = {
        test = "agent-context-test";
        e2e = "agent-context-e2e";
      };
      executables = [ "agent-context" ];
    };
    testEnv.bins.AGENT_CONTEXT_BIN = "agent-context";
    # A fixed seed replays a red property the same on every machine.
    testFlags = [ "--seed=257" ];
  };
  # The installed build skips the suites: `tooling.tests` runs them.
  installed = lib.pipe unwrapped [
    pkgs.haskell.lib.compose.dontCheck
    (pkgs.haskell.lib.compose.setBuildTargets [ "exe:agent-context" ])
    (pkgs.haskell.lib.compose.overrideCabal (_: {
      passthru = {
        inherit tooling;
        check = import ./check.nix {
          inherit pkgs;
          agent-context = installed;
        };
        delivery = import ./delivery.nix {
          inherit pkgs;
          agent-context = installed;
        };
      };
    }))
    pkgs.haskell.lib.compose.justStaticExecutables
  ];
in
installed
