{
  pkgs,
  claude,
  # The dry run's scripts (apps/harness-dry-run), for shell-embedded.
  harnessDryRun,
  # The installed `state`: the harness-dry-run suites write a real run store.
  state,
  # The repository checked, from its flake.nix (`./.`). A path literal, not
  # the flake's `self`: fileset refuses a store path string.
  root,
  # The repository's own writeShellApplication derivations, for shell-embedded.
  extraEmbedded ? [ ],
  # Files the bats suites read besides the shell scripts.
  extraSuiteFiles ? [ ],
  # Directories whose bats suites a check of their own runs.
  ownSuites ? [ ],
}:
let
  inherit (pkgs) lib;

  shellCheck = import ../shell-check { inherit pkgs; };

  formatter = import ./formatter.nix { inherit pkgs; };
  tools = import ./tools.nix { inherit pkgs; };

  typos = import ../typos { inherit pkgs; };
  keyedJsonUpdate = import ../keyed-json { inherit pkgs; };

  # Same text and same shellcheck phase, without building what the text names:
  # keeping the context builds claude-code and `qa`'s browsers, 2.8 GiB against
  # 415 MiB, to lint one file nobody runs. Nothing goes unchecked, since the
  # guards and `qa` have checks of their own. The cost is that a script reached
  # only through such a reference stays unbuilt, so never use it on those.
  dry =
    drv:
    drv.overrideAttrs (old: {
      text = builtins.unsafeDiscardStringContext old.text;
    });

  source = fileset: lib.fileset.toSource { inherit root fileset; };

  # Every shell script in the repository, so a new one is covered by existing.
  # bats suites and their `load`ed helpers are shell too.
  shellFiles = lib.fileset.fileFilter (
    file:
    lib.any file.hasExt [
      "sh"
      "bats"
      "bash"
    ]
  ) root;
  # All but this directory's fixtures, whose deliberate violations the checks
  # below scan on their own.
  justFiles = lib.fileset.difference (lib.fileset.fileFilter (
    file: file.hasExt "just" || file.name == "Justfile"
  ) root) ./.;
  # All but the fixture, whose deliberate violations `shell-limits` scans on their
  # own against an expected list.
  nixFiles = lib.fileset.difference (lib.fileset.fileFilter (
    file: file.hasExt "nix"
  ) root) ./shell-limits-check.nix;

  # The suites that run the real bubblewrap, which GitHub's runner refuses.
  wallSuites = lib.fileset.fileFilter (file: lib.hasSuffix "wall.bats" file.name) root;
  scriptSuites = source (
    lib.fileset.unions (
      [ (lib.fileset.difference shellFiles (lib.fileset.unions (ownSuites ++ [ wallSuites ]))) ]
      ++ extraSuiteFiles
    )
  );
  wallSource = source (
    lib.fileset.union wallSuites (
      lib.fileset.difference shellFiles (lib.fileset.fileFilter (file: file.hasExt "bats") root)
    )
  );
  githubSource = source (root + "/.github");
  shellSource = source shellFiles;
  justSource = source justFiles;
  nixSource = source nixFiles;
  formatSource = source (
    lib.fileset.unions [
      shellFiles
      justFiles
    ]
  );
in
{
  # Lints .github/workflows, and through nixpkgs' wrapped shellcheck every
  # `run:` block in them. The sandbox has no `.git`, so actionlint cannot find
  # its config by itself.
  shell-actionlint =
    pkgs.runCommand "shell-actionlint"
      {
        nativeBuildInputs = [ tools.actionlint ];
      }
      ''
        cd ${githubSource}
        actionlint -config-file .github/actionlint.yaml .github/workflows/*.yml
        touch "$out"
      '';

  # The fragments as they stand. What crosses fragments is left to the assembled
  # scripts, which writeShellApplication checks with the same flags.
  shell-lint =
    pkgs.runCommand "shell-lint"
      {
        nativeBuildInputs = [ tools.shellcheck ];
      }
      ''
        cd ${shellSource}
        mapfile -d "" scripts < <(find . -type f -print0)
        [ "''${#scripts[@]}" -gt 0 ] || { echo "shell-lint: no scripts found" >&2; exit 1; }
        shellcheck ${lib.escapeShellArgs shellCheck.extraFlags} "''${scripts[@]}"
        touch "$out"
      '';

  # The shell inside the Justfile and its imports, which `--dump` flattens without
  # evaluating a backtick. Script names carry the recipe, as `<recipe>.sh` or
  # `<recipe>.line<N>.sh`. `{{ }}` next to sudo is text spliced into a root command.
  shell-just =
    pkgs.runCommand "shell-just"
      {
        nativeBuildInputs = [
          pkgs.jq
          pkgs.just
          tools.shellcheck
        ];
      }
      ''
        extract() { just --justfile "$1" --dump --dump-format json | jq -f ${./just-recipes.jq}; }
        splices() { jq -r '.path as $path | .sudoSplices[] | "\($path): \(.)"' "$1"; }

        extract ${./sudo-splices.just} > fixture.json
        splices fixture.json | diff - ${builtins.toFile "sudo-splices.expected" ''
          after-comment.sh: sudo echo __JUST_x__
          plain.line0.sh: sudo echo __JUST_x__
        ''}

        extract ${justSource}/Justfile > extracted.json

        [ -s extracted.json ] || { echo "shell-just: no recipes extracted" >&2; exit 1; }

        mkdir scripts
        jq --raw-output0 '.path, .text' extracted.json |
          while IFS= read -r -d "" path && IFS= read -r -d "" text; do
            printf '%s' "$text" > "scripts/$path"
          done

        status=0
        (cd scripts && shellcheck ${lib.escapeShellArgs shellCheck.extraFlags} -- *.sh) || status=1

        splices extracted.json > splices
        if [ -s splices ]; then
          cat splices >&2
          echo 'shell-just: {{ }} on a sudo line, use an exported parameter: `recipe $x:` then "$x"' >&2
          status=1
        fi

        [ "$status" -eq 0 ]
        touch "$out"
      '';

  # Shell past a limit belongs in a `.sh`, which every other check here can see.
  # A recipe counts all its body lines, a Nix string what nix-shell-strings.jq
  # counts in the sinks nix-shell-strings.yml names. The fixtures prove both
  # boundaries on every run. See docs/adr/0009-tech-checks.md.
  shell-limits =
    pkgs.runCommand "shell-limits"
      {
        nativeBuildInputs = [
          tools.ast-grep
          pkgs.jq
          pkgs.just
        ];
      }
      ''
        recipe_limit=30
        string_limit=5

        long_recipes() {
          just --justfile "$1" --dump --dump-format json |
            jq '.recipes | to_entries[] | {where: .key, lines: (.value.body | length)}' |
            over "$recipe_limit"
        }
        long_strings() {
          (cd "$1" && ast-grep scan --rule ${./nix-shell-strings.yml} --json=compact .) |
            jq -f ${./nix-shell-strings.jq} |
            over "$string_limit"
        }
        over() {
          jq -r --argjson limit "$1" 'select(.lines > $limit) | "\(.where): \(.lines) lines"' |
            sort -V
        }
        report() {
          [ -s "$1" ] || return 0
          cat "$1" >&2
          echo "shell-limits: $2" >&2
          status=1
        }

        long_recipes ${./shell-limits.just} | diff - ${builtins.toFile "shell-limits-just.expected" ''
          over-limit: 31 lines
          shebang-over-limit: 31 lines
        ''}

        mkdir fixture
        cp ${./shell-limits-check.nix} fixture/shell-limits-check.nix
        long_strings fixture | diff - ${builtins.toFile "shell-limits-nix.expected" ''
          shell-limits-check.nix:103: 6 lines
          shell-limits-check.nix:111: 6 lines
          shell-limits-check.nix:119: 6 lines
          shell-limits-check.nix:127: 6 lines
          shell-limits-check.nix:137: 6 lines
          shell-limits-check.nix:146: 6 lines
          shell-limits-check.nix:154: 6 lines
          shell-limits-check.nix:162: 6 lines
          shell-limits-check.nix:170: 6 lines
          shell-limits-check.nix:178: 6 lines
          shell-limits-check.nix:186: 6 lines
          shell-limits-check.nix:194: 6 lines
        ''}

        long_recipes ${justSource}/Justfile > recipes
        long_strings ${nixSource} > strings

        status=0
        report recipes "recipe over $recipe_limit lines, move to a .sh"
        report strings "Nix shell string over $string_limit lines, move to a .sh and read it in with readFile"

        [ "$status" -eq 0 ]
        touch "$out"
      '';

  # `just format --ci` over the shell and just files alone, so it needs no host
  # and no Nix. treefmt rewrites in place, hence the writable copy.
  shell-format =
    pkgs.runCommand "shell-format"
      {
        nativeBuildInputs = [ formatter ];
      }
      ''
        cp -r --no-preserve=mode ${formatSource} tree
        if ! treefmt --ci --tree-root "$PWD/tree"; then
          diff -ru ${formatSource} tree >&2 || true
          echo "shell-format: not formatted, run just format" >&2
          exit 1
        fi
        touch "$out"
      '';
}
# Linux only: `llm-agents` has no x86_64-darwin package.
// lib.optionalAttrs pkgs.stdenv.isLinux {
  # Every bats suite outside `ownSuites` and `wallSuites`. A suite runs the script beside it
  # with stubs for what it calls, so a new one needs no wiring.
  # Linux only: nothing in CI would see it fail on darwin.
  shell-script-tests =
    pkgs.runCommand "shell-script-tests"
      {
        nativeBuildInputs = [
          tools.bats
          pkgs.jq
          # The guards in lib/ read workflows and rule files with it.
          pkgs.yq-go
          pkgs.git
          # ghcid.sh finds its daemon with pgrep.
          pkgs.procps
          # harness-dry-run.sh serialises runs with it.
          pkgs.flock
          # harness-dry-run.sh detaches a run with its setsid, and the fake
          # bwrap of eval.bats dies with its caller by its setpriv.
          pkgs.util-linux
          # probe-store.sh keeps the probe's runs in SQLite.
          pkgs.sqlite
          state
          # fourmolu-fixpoint.bats runs the real fourmolu.
          tools.fourmolu
        ];
        # So a suite outside this repository finds the shared helper with
        # `bats_load_library test_helper.bash`, where a relative `load` cannot.
        BATS_LIB_PATH = ../shell-check;
      }
      ''
        bats --recursive --formatter tap ${scriptSuites}
        touch "$out"
      '';

  # What the wall around an eval turn hides (apps/harness-dry-run/wall.sh). Its
  # name has no technology's prefix, as no CI job builds it: see `not_in_ci` in
  # the Justfile.
  eval-wall =
    pkgs.runCommand "eval-wall"
      {
        nativeBuildInputs = [
          tools.bats
          pkgs.bubblewrap
          pkgs.jq
          # eval-wall.bats looks for a client left running with pgrep.
          pkgs.procps
        ];
      }
      ''
        bats --recursive --formatter tap ${wallSource}
        touch "$out"
      '';

  # The writeShellApplication derivations no other check builds, so their
  # shellcheck phase runs without a host. Every flavor is listed through
  # `claude`.
  shell-embedded = pkgs.linkFarmFromDrvs "shell-embedded" (
    map dry (
      claude.packages
      ++ [
        claude.factory.wrapper
        claude.factory.relay
        claude.factory.chief
        claude.wake
        claude.listener
      ]
    )
    ++ [
      typos.cli
      (dry harnessDryRun.cli)
      harnessDryRun.gh
      harnessDryRun.relay
      harnessDryRun.verify
      keyedJsonUpdate
    ]
    ++ extraEmbedded
  );
}
