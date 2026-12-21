# `olog`: checks and draws ologs in the house style. Its own cabal package,
# not a kernel feature, so the kernel stays untouched by it.
#
# The result is the installed `olog`; `passthru.tooling` its dev shell,
# runners and checks (programs/haskell). Hand-written in cabal2nix's shape, as
# the kernel's is (programs/agents/kernel/default.nix says why): every
# dependency in olog.cabal is named here too.
{
  pkgs,
  # programs/haskell: the dev shell, runners and checks.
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
      base,
      bytestring,
      containers,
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
      pname = "olog";
      version = "0.1.0";
      # The lint configs too, so the lint check reads them through `src`.
      src = lib.fileset.toSource {
        root = ./.;
        fileset = lib.fileset.unions (
          [
            ./olog.cabal
            ./fourmolu.yaml
            ./.hlint.yaml
          ]
          ++ map (dir: ./. + "/${dir}") sourceDirs
        );
      };
      isLibrary = true;
      isExecutable = true;
      libraryHaskellDepends = [
        base
        containers
        text
      ];
      executableHaskellDepends = [
        base
        bytestring
        optparse-applicative
        text
      ];
      testHaskellDepends = [
        base
        bytestring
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
      mainProgram = "olog";
    };
  # Through callPackage: justStaticExecutables overrides `mkDerivation`.
  unwrapped = pkgs.haskellPackages.callPackage package { };
  # Not `dev`: stdenv takes a dependency's `dev` attribute as its dev output.
  tooling = haskell.mkPackage {
    name = "olog";
    package = unwrapped;
    dir = "programs/olog";
    inherit sourceDirs;
    components = {
      libraries = [ "olog" ];
      testSuites = {
        test = "olog-test";
        e2e = "olog-e2e";
      };
      executables = [ "olog" ];
    };
    testEnv.bins.OLOG_BIN = "olog";
    # A fixed seed replays a red property the same on every machine.
    testFlags = [ "--seed=351" ];
  };
in
# The installed build skips the suites: `tooling.tests` runs them.
lib.pipe unwrapped [
  pkgs.haskell.lib.compose.dontCheck
  (pkgs.haskell.lib.compose.setBuildTargets [ "exe:olog" ])
  pkgs.haskell.lib.compose.justStaticExecutables
  (pkgs.haskell.lib.compose.overrideCabal (drv: {
    passthru = (drv.passthru or { }) // {
      inherit tooling;
    };
  }))
]
