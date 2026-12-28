# checks.agent-context: builds the lock of every text the flavors install and
# compares it with the committed contexts.lock. The sandbox cannot write the
# lock: `just agent-context --update` does, through `passthru.update`.
#
# An installed file that is not its texts fails the build of `built`, and so the
# update too: no lock may record it.
{ pkgs, agent-context }:
{
  # `agents.manifest`'s value, over every flavor.
  manifest,
  # A markdown file full of code fences that hold headings.
  fenceFixture,
}:

let
  inherit (pkgs) lib;

  shellCheck = import ../../tools/shell-check { inherit pkgs; };

  json = name: value: pkgs.writeText name (builtins.toJSON value);

  manifestFile = json "agent-context-manifest.json" manifest;

  built = pkgs.runCommand "contexts.lock" { nativeBuildInputs = [ agent-context ]; } ''
    agent-context lock ${manifestFile} >"$out"
  '';

  update = shellCheck.writeShellApplication {
    name = "agent-context-update";
    runtimeInputs = [
      agent-context
      pkgs.coreutils
      pkgs.git
      pkgs.jq
    ];
    text = ''
      ${lib.toShellVars { inherit built; }}
      ${shellCheck.fragment ./update.sh}
    '';
  };

  fences = json "fences-manifest.json" {
    texts."fences.md" = {
      file = "${fenceFixture}";
      kind = "markdown";
    };
    contexts = { };
    installed = { };
  };

  suites = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./delivery.sh
      ./delivery.bats
      ./update.sh
      ./update.bats
    ];
  };
in
pkgs.runCommand "agent-context-check"
  {
    nativeBuildInputs = [
      agent-context
      pkgs.bats
      pkgs.git
      pkgs.jq
    ];
    # For the suites' `bats_load_library`.
    BATS_LIB_PATH = ../../tools/shell-check;
    # Named here, so this check builds it and its shellcheck runs.
    inherit update;
    passthru = { inherit built update; };
  }
  ''
    if ! agent-context diff ${./contexts.lock} ${built}; then
      echo "Not meant? Fix the text."
      echo "Meant? \`just agent-context --update\` shows"
      echo "the text and writes contexts.lock."
      exit 1
    fi >&2

    headings=$(agent-context lock ${fences} | jq -c '.texts["fences.md"] | map(.[0])')
    [ "$headings" = '["Fences","Task","Where to look","Example","Steps","Output"]' ] ||
      { echo "agent-context: the fence fixture's headings read as $headings" >&2; exit 1; }

    bats --formatter tap ${suites}
    touch "$out"
  ''
