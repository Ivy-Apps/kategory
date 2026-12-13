{
  root,
  pkgs,
  inputs,
  lib ? pkgs.lib,
  # `{ local, factory }` profile lists: see programs/agents. No OpenCode
  # flavor reads `factory`.
  profiles ? { },
}:

import "${root}/programs/opencode" {
  inherit pkgs lib;
  inherit (inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}) opencode;
  agents = import "${root}/adapters/agents.nix" {
    inherit
      root
      pkgs
      inputs
      lib
      profiles
      ;
  };
  dryRunGh = (import "${root}/adapters/harness-dry-run.nix" { inherit root pkgs inputs; }).gh;
}
