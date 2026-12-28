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
  # Shell function: `frontmatter <file>` prints the YAML between its fences.
  frontmatter,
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
      ${lib.toShellVars { built = "${built}"; }}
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

  updateSuite = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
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
      pkgs.yq-go
    ];
    # For update.bats's `bats_load_library`.
    BATS_LIB_PATH = ../../tools/shell-check;
    # Named here, so this check builds it and its shellcheck runs.
    inherit update;
    passthru = { inherit built update; };
  }
  ''
    ${frontmatter}

    if ! agent-context diff ${./contexts.lock} ${built}; then
      echo "Not meant? Fix the text."
      echo "Meant? \`just agent-context --update\` shows"
      echo "the text and writes contexts.lock."
      exit 1
    fi >&2

    # `agent-context lock` compares a role's file with its texts, but not the
    # skills a \`message\` flavor preloads: Claude Code sends those itself, and
    # the file only names them in its frontmatter. The binary is the better home
    # for this compare, once the task that is changing it is merged
    # (.claude/rules/languages.md).
    jq -r '.texts as $texts | .contexts as $contexts
      | .installed | to_entries[] | .key as $flavor | .value
      | select(.preloads == "message") | .files | to_entries[]
      | select(.value.context // "" | startswith("role/"))
      | [ $flavor, .value.context, .key,
          ($contexts[.value.context]
            | map(select($texts[.].kind == "skill") | split("/")[-2]) | join(" ")) ]
      | @tsv' ${manifestFile} >roles
    [ -s roles ] || { echo "agent-context: no role file to compare" >&2; exit 1; }
    while IFS=$'\t' read -r flavor role file skills; do
      fields=$(frontmatter "$file")
      preloads=$(yq '.skills // [] | join(" ")' <<<"$fields")
      [ "$preloads" = "$skills" ] || {
        echo "agent-context: $flavor's $role preloads the skills [$preloads], not its context's [$skills]" >&2
        exit 1
      }
    done <roles

    headings=$(agent-context lock ${fences} | jq -c '.texts["fences.md"] | map(.[0])')
    [ "$headings" = '["Fences","Task","Where to look","Example","Steps","Output"]' ] ||
      { echo "agent-context: the fence fixture's headings read as $headings" >&2; exit 1; }

    bats --formatter tap ${updateSuite}
    touch "$out"
  ''
