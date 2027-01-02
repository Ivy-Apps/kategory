# The dev tooling of a Haskell package in this repo, from one call: its dev
# shell, the runners agents use fastest first, and its test, lint and solver
# checks.
# Ported from Ivy-Apps/haskell-template's flake apps and nix/ghcid. How to use
# and add one: .claude/rules/haskell.md.
{ pkgs }:
let
  inherit (pkgs) lib;
  shellCheck = import ../shell-check { inherit pkgs; };
  hpkgs = pkgs.haskellPackages;

  # The formatters and hlint: the runners, the lint check and treefmt share
  # them. Every fourmolu write goes through fourmolu-fixpoint.
  tools = rec {
    inherit (pkgs) hlint fourmolu;
    cabal-fmt = pkgs.haskell.lib.compose.justStaticExecutables hpkgs.cabal-fmt;
    # fourmolu in place until the files stop changing: one pass of fourmolu
    # alone can leave a file its own check rejects.
    fourmolu-fixpoint = shellCheck.writeShellApplication {
      name = "fourmolu-fixpoint";
      runtimeInputs = [
        fourmolu
        pkgs.coreutils
      ];
      text = shellCheck.fragment ./fourmolu-fixpoint.sh;
    };
  };

  # What the lint runner and the lint check run. typos stays out of `tools`:
  # the default dev shell takes all of those, and has its own typos wrapper.
  linters = lib.attrValues tools ++ [ pkgs.typos ];

  # The repl's GHC, heap capped: the dev shell's own ghc, found on PATH.
  ghcCapped = shellCheck.writeShellApplication {
    name = "ghc-capped";
    runtimeInputs = [ ];
    text = ''
      startup_script=${./ghc-capped.ghci}
    ''
    + shellCheck.fragment ./ghc-capped.sh;
  };

  # A suite's environment as `export` lines: `env` verbatim, a path copied to
  # the store so a sandboxed check can read it, and each of `bins`
  # the path `binPath` gives the executable it names.
  exports =
    binPath:
    {
      env ? { },
      bins ? { },
    }:
    lib.concatLines (
      lib.mapAttrsToList (var: value: "export ${var}=${lib.escapeShellArg "${value}"}") env
      ++ lib.mapAttrsToList (var: exe: "export ${var}=${binPath exe}") bins
    );

  # Every default-language and default-extensions of a .cabal file's text as
  # GHC's `-X` flags: hlint does not read that file, and without
  # OverloadedRecordDot it calls the brackets in `(cfg m).fuel` redundant. A
  # field's value ends at the first word with no capital, the next field's name.
  languageFlags =
    cabal:
    let
      groupsOf = regex: text: lib.filter lib.isList (builtins.split regex text);
      valuesOf = field: lib.concatLists (groupsOf "([A-Z][A-Za-z0-9]*)" (lib.elemAt field 1));
    in
    lib.pipe cabal [
      (groupsOf "default-(language|extensions):(([[:space:],]+[A-Z][A-Za-z0-9]*)+)")
      (lib.concatMap valuesOf)
      lib.unique
      (map (word: "-X${word}"))
    ];
in
{
  inherit tools;

  # `hoogle "<type or name>"` over GHC's own packages and the direct
  # dependencies of the packages `toolings` were made for (mkPackage's
  # results), offline. Not nixpkgs' hoogleWithPackages: it indexes the whole
  # closure and keeps 800 MiB of docs in the installed one.
  hoogle =
    toolings:
    let
      dependencies = lib.unique (
        lib.concatMap (tooling: lib.concatMap withParts tooling.dependencies) toolings
      );
      # A package and those of its dependencies its own name begins, such as
      # hspec's hspec-expectations: `shouldBe` is documented only there.
      withParts =
        dep:
        [ dep ]
        ++ lib.filter (
          part: part ? haddockDir && lib.hasPrefix "${dep.pname}-" part.pname
        ) dep.getCabalDeps.libraryHaskellDepends;
      generate = shellCheck.writeShellApplication {
        name = "hoogle-database";
        runtimeInputs = [
          hpkgs.hoogle
          pkgs.coreutils
        ];
        text = shellCheck.fragment ./hoogle-database.sh;
      };
      database = pkgs.runCommand "hoogle-database" { } ''
        ${lib.getExe generate} "$out" ${hpkgs.ghc.doc}/share/doc/ghc/html/libraries ${
          lib.escapeShellArgs (
            lib.concatMap (dep: [
              dep.pname
              "${dep.haddockDir dep}"
            ]) dependencies
          )
        }
      '';
    in
    shellCheck.writeShellApplication {
      name = "hoogle";
      runtimeInputs = [ (pkgs.haskell.lib.compose.justStaticExecutables hpkgs.hoogle) ];
      text = ''
        exec hoogle search --database=${database} "$@"
      '';
    };

  # Every name it makes starts with `name`: the flake wires `shell` as
  # `devShells.<name>` and merges `apps`, `<name>-quick-typecheck` and the rest,
  # into its apps, since the quick runners spawn `nix develop .#<name>`.
  mkPackage =
    {
      name,
      # The Haskell derivation, before justStaticExecutables.
      package,
      # Its directory as a path, `./.`. What evaluation reads comes from here,
      # not `package.src`: an evaluation that builds nothing, as `nix flake
      # check --no-build`, copies no source to the store.
      root,
      # Its Haskell source dirs from `root`: the linters and ghcid's staleness
      # check read them.
      sourceDirs,
      # Its cabal components by name: `libraries` (the main one too) and
      # `executables` lists, `testSuites` a runner call to its suite. `test`
      # is the unit suite, the one the quick runners run. A call names its
      # suite's spec dir too: quick-test counts the specs it skips there, and
      # `tests` makes a part of each.
      # `unitSuites`, optional, a feature to its slice of the unit suite: each
      # gets only a runner, `<name>-test-<feature>`, since the unit suite
      # already runs and checks its specs. A unit suite's runner builds only
      # that suite; any other suite's builds every component first, since
      # its specs may run the executables `testEnv.bins` names.
      components,
      # What the suites read from the environment: `env` the values, `bins`
      # the variables naming a built executable (see `exports`).
      testEnv ? { },
      testFlags ? [ ],
    }:
    let
      # `root` from the repository root, where the runners enter it. By a root
      # file, as Deslop reads `../..` as an import of the whole repository.
      dir = lib.removePrefix "${toString (dirOf ../../.hlint.yaml)}/" (toString root);
      inherit (components) testSuites;
      unitSuites = components.unitSuites or { };
      libraries = components.libraries or [ ];
      executables = components.executables or [ ];
      target = kind: component: "${package.pname}:${kind}:${component}";
      # quick-test's hspec failure report, for `--rerun`, from the package dir.
      failureReport = "dist-newstyle/hspec-failures";

      # In a block, so one directive covers it: each script reads some.
      config = settings: ''
        # shellcheck disable=SC2034 # each script reads some
        {
        ${lib.toShellVars settings}
        }
      '';
      # The session's client reads nothing of `package`: that would evaluate
      # the GHC package set on every quick call. It globs the .cabal file.
      ghcidConfig = config {
        inherit name;
        package_dir = dir;
        source_dirs = sourceDirs;
        # The suites quick-test skips, each key naming its spec dir too.
        skipped_dirs = lib.attrNames (removeAttrs testSuites [ "test" ]);
        test_flags = testFlags;
        failure_report = failureReport;
        # An edit here changes the dev shell a session runs in: respawn it.
        respawn_on = [
          "flake.nix"
          "flake.lock"
          "${dir}/default.nix"
        ];
      };
      cabalConfig = config {
        cabal_file = "${package.pname}.cabal";
        source_dirs = sourceDirs;
        hlint_flags = [
          "--hint=${../../.hlint.yaml}"
        ]
        ++ languageFlags (builtins.readFile "${toString root}/${package.pname}.cabal");
        typos_config = "${../../.typos.toml}";
        test_flags = testFlags;
        failure_report = failureReport;
        bins = testEnv.bins or { };
        # The unit suite first: multi-unit GHCi evaluates an expression in the
        # first unit only, and quick-test's hook needs its `Main.spec`.
        components = [
          (target "test" testSuites.test)
        ]
        ++ map (target "test") (lib.attrValues (removeAttrs testSuites [ "test" ]))
        ++ map (target "lib") libraries
        ++ map (target "exe") executables;
      };
      # cabal's solver takes no executable from an installed package, so with
      # no Hackage index it cannot meet a `build-tool-depends` (hspec-discover)
      # from the GHC package db: Cabal-7107. This config's one repository is a
      # local one of the sources of the package's Haskell build tools, which
      # cabal then builds offline into its store, once per machine.
      cabalEnv = {
        CABAL_CONFIG = "${toolRepository}/config";
      }
      // (testEnv.env or { });
      toolRepository =
        pkgs.runCommand "${name}-build-tools" { nativeBuildInputs = [ pkgs.cabal-install ]; }
          ''
            mkdir -p "$out/sdists"
            ${lib.concatMapStrings (tool: ''
              cp ${tool.src} "$out/sdists/${tool.pname}-${tool.version}.tar.gz"
            '') buildTools}
            printf 'repository build-tools\n  url: file+noindex://%s\n' "$out/sdists" > "$out/config"
            # cabal writes the index cache into the repository: here, while
            # it is still writable.
            CABAL_DIR=$TMPDIR CABAL_CONFIG=$out/config cabal list > /dev/null
          '';
      buildTools = lib.filter (dep: dep ? isHaskellLibrary) (
        lib.concatMap (deps: package.getCabalDeps.${deps}) [
          "libraryToolDepends"
          "executableToolDepends"
          "testToolDepends"
        ]
      );
      report = shellCheck.fragment ./report.sh;
      cabal = shellCheck.fragment ./cabal.sh;
      ghcid = shellCheck.fragment ./ghcid.sh;
      # A session spawned by other scripts or for other values is respawned.
      # The values include the suites' environment, so a session never runs
      # specs against a step table it no longer matches.
      version = builtins.hashString "sha256" (
        ghcidConfig + report + cabal + ghcid + builtins.toJSON (testEnv.env or { })
      );
      # The repl inherits these from the dev shell; the runners set them.
      cabalScript = cabalConfig + exports (_: "") { env = cabalEnv; } + report + cabal;
      ghcidScript = ghcidConfig + config { inherit version; } + report + ghcid;

      # `<name>-<call>`, running `command` (the script's `run_<call>`) in the
      # package directory, or where it is started when `enter` is false.
      script =
        {
          call,
          text,
          runtimeInputs,
          command ? "run_${lib.replaceStrings [ "-" ] [ "_" ] call}",
          enter ? true,
          write ? shellCheck.writeShellApplication,
        }:
        write {
          name = "${name}-${call}";
          inherit runtimeInputs;
          text = lib.concatLines (
            [ text ]
            ++ lib.optionals enter [
              "root=$(git rev-parse --show-toplevel)"
              ''cd "$root"/${lib.escapeShellArg dir}''
            ]
            ++ [ ''${command} "$@"'' ]
          );
        };
      # `programs` beside git, which finds the package directory, and
      # `script`'s `call` and optional `command`.
      cabalRunner =
        programs: args:
        script (
          {
            text = cabalScript;
            runtimeInputs = [ pkgs.git ] ++ programs;
          }
          // args
        );
      # Cheap to evaluate, since an agent waits on it: the toolchain comes
      # with the dev shell a session spawns in, and nix, git and pgrep (procps
      # pulls in systemd) are the caller's. GNU stat on Darwin too: the
      # freshness checks read `stat -c`.
      ghcidRuntime = [
        pkgs.coreutils
        pkgs.findutils
      ];
      ghcidRunner =
        call:
        script {
          inherit call;
          text = ghcidScript;
          runtimeInputs = ghcidRuntime ++ [ watchdog ];
          write = shellCheck.writeQuickApplication;
        };
      watchdog = script {
        call = "ghcid-watchdog";
        text = ghcidScript;
        runtimeInputs = ghcidRuntime;
        enter = false;
        write = shellCheck.writeQuickApplication;
      };
      # What the session runs `cabal repl` through, inside the dev shell.
      repl = script {
        call = "repl";
        text = cabalScript;
        runtimeInputs = [ ];
        enter = false;
      };

      shell = hpkgs.shellFor (
        {
          packages = _: [ package ];
          nativeBuildInputs = [
            pkgs.cabal-install
            pkgs.ghcid
            repl
            ghcCapped
          ]
          ++ lib.attrValues tools;
        }
        // cabalEnv
      );
      toolchain = shell.nativeBuildInputs;

      # `run` is cabal.sh's run_test (a unit suite), run_test_bins or run_coverage.
      testRunner =
        run: call: suite:
        cabalRunner toolchain {
          inherit call;
          command = "${run} ${lib.escapeShellArg suite}";
        };
      runners =
        lib.mapAttrs (
          key: testRunner (if key == "test" then "run_test" else "run_test_bins") key
        ) testSuites
        // lib.mapAttrs' (feature: suite: {
          name = "test-${feature}";
          value = testRunner "run_test" "test-${feature}" suite;
        }) unitSuites
        // {
          quick-typecheck = ghcidRunner "quick-typecheck";
          quick-test = ghcidRunner "quick-test";
          build = cabalRunner toolchain { call = "build"; };
          coverage = testRunner "run_coverage" "coverage" testSuites.test;
          # The linters and formatters alone: no GHC toolchain to fetch or evaluate.
          lint = cabalRunner linters { call = "lint"; };
          format = cabalRunner (lib.attrValues tools) { call = "format"; };
          accept = cabalRunner ghcidRuntime { call = "accept"; };
        };

      # The package with every suite compiled and their binaries installed,
      # run by `tests`, never in its checkPhase: one build for every suite.
      # Not justStaticExecutables: nothing installs it, and its GHC-reference
      # guard is for installed binaries. No haddock: nobody reads it here.
      # `package` must keep doCheck on: Setup builds the suites only then.
      testBuild = pkgs.haskell.lib.compose.overrideCabal (drv: {
        checkPhase = ":";
        doHaddock = false;
        # No profiling libs: each would compile every module twice, for .p_o.
        enableLibraryProfiling = false;
        # No shared libs, to save compile time in CI: each needs every module's
        # .dyn_o too, and the suites and executables link the static ones.
        enableSharedLibraries = false;
        postInstall = (drv.postInstall or "") + ''
          install -Dm755 -t "$out/bin" ${
            lib.concatMapStringsSep " " (suite: "dist/build/${suite}/${suite}") (lib.attrValues testSuites)
          }
        '';
      }) package;
    in
    {
      inherit shell;
      # The Haskell packages it depends on, but for GHC's own: those are null.
      dependencies = lib.filter (dep: dep != null) (
        lib.concatMap (deps: package.getCabalDeps.${deps}) [
          "libraryHaskellDepends"
          "executableHaskellDepends"
          "testHaskellDepends"
        ]
      );
      apps = lib.mapAttrs' (call: drv: {
        name = "${name}-${call}";
        value = {
          type = "app";
          program = lib.getExe drv;
        };
      }) runners;
      # Every script it makes, so a check runs their shellcheck.
      scripts = map (drv: drv.checked or drv) (
        lib.attrValues runners
        ++ [
          watchdog
          repl
          ghcCapped
          tools.fourmolu-fixpoint
        ]
      );
      # A check per suite, keyed as `testSuites`, over the one `testBuild`. The
      # unit suite runs whole. Any other is a part per spec file, so Nix runs
      # them side by side, plus a `leftover` part for the examples no file's
      # label takes, usually none.
      tests =
        let
          # In a writable copy of the source: goldens are paths relative to it.
          # The executables the suites run are the test build's own. ctx's store
          # goes in the build's dir: a darwin build shares the host's /tmp. A
          # UTF-8 locale, as the Haskell builder's checkPhase has: a spec encodes
          # a non-ASCII FilePath by it. glibc has C.UTF-8 built in. A failed
          # check prints its whole log, so the log holds failed examples only.
          run =
            checkName: suite: flags:
            pkgs.runCommand checkName
              {
                nativeBuildInputs = package.getCabalDeps.testToolDepends;
                LANG = "C.UTF-8";
              }
              ''
                cp -r ${package.src} src && chmod -R u+w src && cd src
                ${exports (exe: "${testBuild}/bin/${exe}") testEnv}export CTX_STORE=$TMPDIR/ctx
                ${testBuild}/bin/${lib.escapeShellArg suite} --no-color --format=failed-examples ${
                  lib.escapeShellArgs (testFlags ++ flags)
                }
                touch "$out"
              '';
          # hspec-discover's label of each spec file in `specDir`:
          # App/E2E/ChiefSpec.hs is `App.E2E.Chief`. It carries no store
          # context, as it goes in a derivation's name.
          labelsIn =
            specDir:
            lib.pipe (lib.filesystem.listFilesRecursive specDir) [
              (map (file: builtins.unsafeDiscardStringContext (lib.removePrefix "${specDir}/" file)))
              (lib.filter (lib.hasSuffix "Spec.hs"))
              (map (file: lib.replaceStrings [ "/" ] [ "." ] (lib.removeSuffix "Spec.hs" file)))
            ];
          # hspec matches a substring of `/label/group/item/`: without the
          # slashes `App.E2E.Hooks` also takes `App.E2E.HooksSpans`.
          pattern = label: "/${label}/";
          split =
            call: suite:
            let
              labels = labelsIn "${toString root}/${call}";
              part =
                label:
                run "${name}-${call}-${label}" suite [
                  "--match=${pattern label}"
                  "--fail-on=empty"
                ];
              leftover = run "${name}-${call}-leftover" suite (map (label: "--skip=${pattern label}") labels);
            in
            pkgs.linkFarmFromDrvs "${name}-${call}" (map part labels ++ [ leftover ]);
        in
        lib.mapAttrs split (removeAttrs testSuites [ "test" ])
        // {
          test = run "${name}-test" testSuites.test [ ];
        };
      # The lint runner's checks over the package's source.
      lint = pkgs.runCommand "${name}-lint" { } ''
        cd ${package.src}
        ${lib.getExe (script {
          call = "lint";
          text = cabalScript;
          runtimeInputs = linters;
          enter = false;
        })}
        touch "$out"
      '';
      # cabal plans the package, build tools included, offline from the dev
      # shell's GHC and `cabalEnv`'s config: it fails on a Cabal-7107 rejection.
      solver = pkgs.runCommand "${name}-solver" ({ nativeBuildInputs = toolchain; } // cabalEnv) ''
        cp -r ${package.src} src
        chmod -R u+w src
        cd src
        # The source has no cabal.project: tests on, as the package's sets them.
        CABAL_DIR=$TMPDIR cabal build --dry-run --enable-tests all
        touch "$out"
      '';
    };
}
