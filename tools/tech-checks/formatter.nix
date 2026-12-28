# The single door behind `nix fmt` and `just format`: one treefmt, one entry per
# language, so `just format --ci` enforces them all.
{ pkgs }:
let
  shellCheck = import ../shell-check { inherit pkgs; };
  tools = import ./tools.nix { inherit pkgs; };

  # `just --fmt` at the root formats that one file and skips its imports, so an
  # imported file only gets formatted by naming it.
  justFormatEach = shellCheck.writeShellApplication {
    name = "just-format-each";
    runtimeInputs = [ pkgs.just ];
    text = ''
      for file in "$@"; do
        just --fmt --justfile "$file"
      done
    '';
  };

  emDashFix = shellCheck.writeShellApplication {
    name = "em-dash-fix";
    runtimeInputs = [
      pkgs.gnugrep
      pkgs.gnused
    ];
    text = shellCheck.fragment ./em-dash-fix.sh;
  };
in
pkgs.treefmt.withConfig {
  runtimeInputs = [
    pkgs.nixfmt
    pkgs.shfmt
    justFormatEach
    tools.biome
    tools.ruff
    tools.fourmolu-fixpoint
    tools.cabal-fmt
    emDashFix
  ];
  settings = {
    # treefmt warns by default, too loud for a repo where most files have no formatter.
    on-unmatched = "info";
    formatter = {
      nixfmt = {
        command = "nixfmt";
        includes = [ "*.nix" ];
      };
      shfmt = {
        command = "shfmt";
        options = [
          "-i"
          "2"
          "-ci"
          "-w"
        ];
        includes = [
          "*.sh"
          "*.bats"
          "*.bash"
        ];
      };
      just = {
        command = "just-format-each";
        includes = [
          "Justfile"
          "*.just"
        ];
      };
      biome = {
        command = "biome";
        options = [
          "format"
          "--write"
        ];
        includes = [
          "apps/playwright/*.ts"
          "apps/playwright/*.json"
          "apps/playwright/**/*.ts"
          "backends/opencode/**/*.js"
        ];
      };
      ruff = {
        command = "ruff";
        options = [ "format" ];
        includes = [ "*.py" ];
      };
      # fourmolu in place to a fixpoint, so the runners' check passes after one
      # run. Config rule: tools/haskell/fourmolu-fixpoint.sh.
      fourmolu = {
        command = "fourmolu-fixpoint";
        includes = [ "*.hs" ];
      };
      cabal-fmt = {
        command = "cabal-fmt";
        options = [ "--inplace" ];
        includes = [ "*.cabal" ];
      };
      # The repo writes `-`, never an em-dash. Excluded: files whose em-dash is
      # the subject (the rule, its samples, the kernel's em-dash handling and
      # its tests), the license, test fixtures and the evals' patches, real code
      # as it was. Whole files, as treefmt cannot exclude a line.
      em-dash = {
        command = "em-dash-fix";
        includes = [ "*" ];
        excludes = [
          "LICENSE"
          "frontend/instructions/agent.md"
          "kernel/features/facts/review/Facts/Review/Logic/Handback.hs"
          "kernel/features/facts/review/tests/Facts/Review/Logic/HandbackSpec.hs"
          "frontend/vale/samples/**"
          "kernel/golden/**"
          "**/fixtures/**"
          "apps/harness-dry-run/evals/**/*.patch"
        ];
      };
    };
  };
}
