# What a rebuild writes into ~/.claude, before any wrapper runs.
{
  pkgs,
  lib,
  foldTargets,
  # The base flavor's settings.json and CLAUDE.md.
  settingsFile,
  instructionsFile,
  # name -> the role's rendered agents/<name>.md.
  agentSources,
}:

let
  shellCheck = import ../../../tools/shell-check { inherit pkgs; };
  home = import ../codegen/home.nix { inherit lib; };
  replaceFile = shellCheck.fragment ./replace.sh;

  # Everything a rebuild places, read back from this one fold, so no script
  # installs a target with two sources.
  files = foldTargets ([ (home.lead settingsFile instructionsFile) ] ++ home.roles agentSources);
  install = path: ''
    replace_file ${files.${path}} "$HOME/${path}"
  '';
in
rec {
  # Writes the base settings and instructions on every rebuild so both files
  # exist before the first `claude` invocation. Each wrapper then overwrites
  # them at launch time, and both go through replace_file: a rebuild runs while
  # sessions read these files.
  activationScript =
    replaceFile
    + ''
      mkdir -p "$HOME/.claude"
    ''
    + install home.settings
    + install home.instructions;

  # activationScript for a dev shell, where no Home Manager places `agentFiles`:
  # the install shells run on machines that have none yet.
  shellActivationScript =
    activationScript
    + ''
      mkdir -p "$HOME/.claude/agents"
    ''
    + lib.concatMapStrings (name: install (home.role name)) (lib.attrNames agentSources);

  # home.file entries for the subagents, by target path.
  #
  # `force`: a dev shell may have installed a plain copy here, see
  # shellActivationScript. Home Manager would keep backing it up, and abort once
  # a backup already exists.
  toHomeFiles =
    sources:
    lib.mapAttrs (_: source: {
      inherit source;
      force = true;
    }) (foldTargets (home.roles sources));
}
