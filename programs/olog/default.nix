# `olog`: checks and draws ologs in the house style. Its own cabal package,
# not a kernel feature, so the kernel stays untouched by it.
#
# The result is the installed `olog`, wrapped with the d2 and rsvg-convert it
# draws with; `passthru.tooling` its dev shell,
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
  # `olog render`'s d2 and rsvg-convert, first on the installed one's PATH:
  # the pinned d2 is what draws the same SVG bytes every time.
  # librsvg's output named: stdenv swaps a bare multi-output input for its
  # `dev`, which lacks the binary, on the runners' PATH (mkPackage's toolchain).
  drawTools = [
    pkgs.d2
    (lib.getBin pkgs.librsvg)
  ];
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
      http-types,
      network,
      optparse-applicative,
      process,
      temporary,
      text,
      unix,
      wai,
      warp,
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
        bytestring
        containers
        directory
        filepath
        http-types
        network
        process
        text
        unix
        wai
        warp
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
        http-types
        network
        process
        temporary
        text
        unix
      ];
      # The tools `olog render` runs: the checks run the unwrapped binary.
      testToolDepends = [ hspec-discover ] ++ drawTools;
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
  # The installed build skips the suites: `tooling.tests` runs them.
  built = lib.pipe unwrapped [
    pkgs.haskell.lib.compose.dontCheck
    (pkgs.haskell.lib.compose.setBuildTargets [ "exe:olog" ])
    pkgs.haskell.lib.compose.justStaticExecutables
  ];
in
pkgs.runCommand "olog"
  {
    nativeBuildInputs = [ pkgs.makeWrapper ];
    meta.mainProgram = "olog";
    passthru = { inherit tooling; };
  }
  ''
    makeWrapper ${lib.getExe built} "$out/bin/olog" \
      --prefix PATH : ${lib.makeBinPath drawTools}
  ''
