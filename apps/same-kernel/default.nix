# `same-kernel`: proves that two builds of `state` behave alike, by hand on a
# machine that has a run store. Linux only: bubblewrap is. Its own cabal
# package and on no profile, as it shares no code with the kernel.
#
# The result is the installed `same-kernel`; `passthru.tooling` its dev shell,
# runners and checks (tools/haskell). Hand-written in cabal2nix's shape, as
# apps/olog is: every dependency in same-kernel.cabal is named here too.
{
  pkgs,
  # tools/haskell: the dev shell, runners and checks.
  haskell,
  # The kernel the e2e specs run: this checkout's own.
  state,
}:
let
  inherit (pkgs) lib;
  # One folder with all the case sandbox needs beside a kernel, so its PATH is
  # one fixed `bin` (src/SameKernel/Fixture.hs, `Tools`).
  tools = pkgs.buildEnv {
    name = "same-kernel-tools";
    paths = [
      pkgs.bash
      pkgs.bubblewrap
      pkgs.coreutils
      pkgs.gitMinimal
      pkgs.libfaketime
    ];
    pathsToLink = [
      "/bin"
      "/lib"
    ];
  };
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
      async,
      base,
      bytestring,
      containers,
      directory,
      filepath,
      hedgehog,
      hspec,
      hspec-discover,
      hspec-hedgehog,
      process,
      sqlite-simple,
      temporary,
      text,
      time,
    }:
    mkDerivation {
      pname = "same-kernel";
      version = "0.1.0";
      # fourmolu's config too, so the lint check reads it through `src`.
      src = lib.fileset.toSource {
        root = ./.;
        fileset = lib.fileset.unions (
          [
            ./same-kernel.cabal
            ./fourmolu.yaml
          ]
          ++ map (dir: ./. + "/${dir}") sourceDirs
        );
      };
      isLibrary = true;
      isExecutable = true;
      libraryHaskellDepends = [
        aeson
        async
        base
        bytestring
        containers
        directory
        filepath
        process
        sqlite-simple
        temporary
        text
        time
      ];
      executableHaskellDepends = [
        base
        bytestring
        directory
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
        hspec-hedgehog
        process
        sqlite-simple
        temporary
        text
        time
      ];
      testToolDepends = [ hspec-discover ];
      license = lib.licenses.mit;
      mainProgram = "same-kernel";
    };
  # Through callPackage: justStaticExecutables overrides `mkDerivation`.
  unwrapped = pkgs.haskellPackages.callPackage package { };
  # Not `dev`: stdenv takes a dependency's `dev` attribute as its dev output.
  tooling = haskell.mkPackage {
    name = "same-kernel";
    package = unwrapped;
    root = ./.;
    inherit sourceDirs;
    components = {
      libraries = [ "same-kernel" ];
      testSuites = {
        test = "same-kernel-test";
        e2e = "same-kernel-e2e";
      };
      executables = [ "same-kernel" ];
    };
    testEnv = {
      env = {
        SAME_KERNEL_TOOLS = tools;
        STATE_BIN = lib.getExe state;
      };
      bins.SAME_KERNEL_BIN = "same-kernel";
    };
    # A fixed seed replays a red property the same on every machine.
    testFlags = [ "--seed=351" ];
  };
  # The installed build skips the suites: `tooling.tests` runs them.
  built = lib.pipe unwrapped [
    pkgs.haskell.lib.compose.dontCheck
    (pkgs.haskell.lib.compose.setBuildTargets [ "exe:same-kernel" ])
    pkgs.haskell.lib.compose.justStaticExecutables
  ];
in
pkgs.runCommand "same-kernel"
  {
    nativeBuildInputs = [ pkgs.makeWrapper ];
    meta.mainProgram = "same-kernel";
    passthru = { inherit tooling; };
  }
  ''
    makeWrapper ${lib.getExe built} "$out/bin/same-kernel" \
      --set SAME_KERNEL_TOOLS ${tools}
  ''
