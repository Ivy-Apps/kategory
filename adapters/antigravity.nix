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
  # Lazy too: their names and config folders, never a package.
  otherFlavors = {
    claude-code = (import "${root}/adapters/claude-code.nix" args).flavors;
    opencode = (import "${root}/adapters/opencode.nix" args).flavors;
  };
}
