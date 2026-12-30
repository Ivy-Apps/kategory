{
  root,
  pkgs,
  inputs,
  lib ? pkgs.lib,
}:

let
  args = {
    inherit
      root
      pkgs
      inputs
      lib
      ;
  };
in
import "${root}/backends/antigravity" {
  inherit pkgs lib;
  # Lazy: not every system has it.
  agy = inputs.llm-agents-antigravity.packages.${pkgs.stdenv.hostPlatform.system}.antigravity-cli;
  agentsFor = secrets: import "${root}/adapters/agents.nix" (args // { inherit secrets; });
  # Only folders and names, never a whole flavor.
  otherFlavors = {
    claudeConfigDirs = lib.mapAttrsToList (
      _: flavor: flavor.configDir
    ) (import "${root}/adapters/claude-code.nix" args).flavors;
    opencodeNames = lib.attrNames (import "${root}/adapters/opencode.nix" args).flavors;
  };
}
