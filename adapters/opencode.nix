{
  root,
  pkgs,
  inputs,
  lib ? pkgs.lib,
  # `{ local, factory }` profile lists: see frontend. No OpenCode
  # flavor reads `factory`.
  profiles ? { },
}:

let
  agents = import "${root}/adapters/agents.nix" {
    inherit
      root
      pkgs
      inputs
      lib
      profiles
      ;
  };
in
import "${root}/backends/opencode" {
  inherit pkgs lib agents;
  inherit (inputs.llm-agents-opencode.packages.${pkgs.stdenv.hostPlatform.system}) opencode;
  dryRunGh = (import "${root}/adapters/harness-dry-run.nix" { inherit root pkgs inputs; }).gh;
  # The pr-review workflow's loop, for checks.opencode-headless's resume.
  inherit
    (import "${root}/apps/pr-review" {
      inherit pkgs;
      inherit (agents) state;
    })
    reviewLoop
    ;
}
