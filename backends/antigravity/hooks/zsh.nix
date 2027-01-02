# agy -> the agy that every launcher and check here runs. On macOS it finds a
# `zsh` of ours first on its PATH: there it runs an agent's command as `zsh -c`,
# whatever SHELL is, and zsh reads no BASH_ENV.
#
# That `zsh` is a bash script: bash sources env.sh before line 1, so a refused
# command never reaches zsh. Not a ZDOTDIR of ours: zsh reads /etc/zshenv first,
# which may change it.
{ pkgs, lib }:
agy:

let
  inherit (import ../../../tools/shell-check { inherit pkgs; }) writeShellApplication;

  zsh = writeShellApplication {
    name = "zsh";
    # --no-rcs: no startup file but /etc/zshenv, so none of the user's or the
    # project's undoes what env.sh set. Not -f, which an emulated sh reads as "no
    # globs". zsh takes --emulate as its first option only.
    # Limit: an emulated sh still reads ~/.profile with -l and $ENV with -i. The
    # guard holds all the same, as bash has run it by then.
    text = ''
      emulate=()
      if [[ ''${1-} == --emulate ]]; then emulate=("''${@:1:2}"); shift "''${#emulate[@]}"; fi
      exec ${lib.getExe pkgs.zsh} "''${emulate[@]}" --no-rcs "$@"
    '';
  };
in
if pkgs.stdenv.hostPlatform.isDarwin then
  writeShellApplication {
    name = "agy";
    runtimeInputs = [ zsh ];
    text = ''exec ${lib.getExe agy} "$@"'';
    passthru = { inherit (agy) version; };
  }
else
  agy
