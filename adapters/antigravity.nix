{
  root,
  pkgs,
  inputs,
  lib ? pkgs.lib,
}:

import "${root}/backends/antigravity" {
  inherit pkgs lib;
  # Lazy: not every system has it.
  agy = inputs.llm-agents-antigravity.packages.${pkgs.stdenv.hostPlatform.system}.antigravity-cli;
  agents = import "${root}/adapters/agents.nix" {
    inherit
      root
      pkgs
      inputs
      lib
      ;
  };
}
