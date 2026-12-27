# `olog`: checks and draws ologs in the house style, which it owns: a folder's
# `olog.d2` and `equations.tex` become `olog.svg`, `olog.png` and `olog.html`.
# Its own cabal package, not a kernel feature, so the kernel stays untouched
# by it.
#
# The result is the installed `olog`, wrapped with the d2 and rsvg-convert it
# draws with; `passthru.tooling` its dev shell, runners and checks
# (programs/haskell); `passthru.example` the drawn olog the category-theorist's
# instructions name; `passthru.saved` the check of docs/ologs. Hand-written in
# cabal2nix's shape, as the kernel's is (programs/agents/kernel/default.nix
# says why): every dependency in olog.cabal is named here too.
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
      optparse-applicative,
      process,
      temporary,
      text,
      transformers,
    }:
    mkDerivation {
      pname = "olog";
      version = "0.1.0";
      # fourmolu's config too, so the lint check reads it through `src`.
      src = lib.fileset.toSource {
        root = ./.;
        fileset = lib.fileset.unions (
          [
            ./olog.cabal
            ./fourmolu.yaml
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
        filepath
        process
        text
        transformers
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
    root = ./.;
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
  installed =
    pkgs.runCommand "olog"
      {
        nativeBuildInputs = [ pkgs.makeWrapper ];
        meta.mainProgram = "olog";
        passthru = {
          inherit tooling;
          example = drawOlog "harness-overview";
          saved = savedOlogs;
        };
      }
      ''
        makeWrapper ${lib.getExe built} "$out/bin/olog" \
          --prefix PATH : ${lib.makeBinPath drawTools}
      '';
  # Every olog in docs/ologs draws, and its saved `olog.svg` is that drawing, so
  # a change to the tool or a source cannot leave one stale. Compared on
  # x86_64-linux alone: another CPU's d2 may round a coordinate differently.
  savedOlogs = pkgs.runCommand "ologs" { } ''
    ${lib.concatMapStrings (slug: ''
      drawn=${drawOlog slug}/olog.svg
      ${lib.optionalString (pkgs.stdenv.hostPlatform.system == "x86_64-linux") ''
        cmp "$drawn" ${../../docs/ologs + "/${slug}/olog.svg"} || {
          echo "ERROR: docs/ologs/${slug}/olog.svg is not what olog.d2 and equations.tex draw. If the new drawing is right: cp $drawn docs/ologs/${slug}/olog.svg" >&2
          exit 1
        }
      ''}
    '') (lib.attrNames (builtins.readDir ../../docs/ologs))}
    touch "$out"
  '';
  # A saved olog's two sources and what `olog render` draws from them. Without
  # a font rsvg-convert leaves the PNG's labels blank and still exits 0. It
  # ignores the font d2 embeds in the SVG, Source Sans Pro, so that is the one
  # here: a wider font runs the title off the picture.
  drawOlog =
    slug:
    pkgs.runCommand "olog-${slug}"
      {
        nativeBuildInputs = [ installed ];
        FONTCONFIG_FILE = pkgs.makeFontsConf { fontDirectories = [ pkgs.source-sans-pro ]; };
        # Without the saved drawing: the example's path then changes only with
        # its sources or the tool.
        src = builtins.path {
          name = "olog-${slug}-source";
          path = ../../docs/ologs + "/${slug}";
          filter = path: _: baseNameOf path != "olog.svg";
        };
      }
      ''
        mkdir "$out"
        cp "$src"/* "$out"
        olog render "$out"
      '';
in
installed
