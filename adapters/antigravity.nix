{
  root,
  pkgs,
  inputs,
  lib ? pkgs.lib,
}:

let
  bind =
    adapter:
    import adapter {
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
  agentsFor =
    secrets:
    import "${root}/adapters/agents.nix" {
      inherit
        root
        pkgs
        inputs
        lib
        secrets
        ;
    };
  # Lazy too: their names and config folders, never a package.
  otherFlavors = {
    claude-code = (bind "${root}/adapters/claude-code.nix").flavors;
    opencode = (bind "${root}/adapters/opencode.nix").flavors;
  };
}
