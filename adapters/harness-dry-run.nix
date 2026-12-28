{
  root,
  pkgs,
  inputs,
}:

let
  claude = import "${root}/adapters/claude-code.nix" { inherit root pkgs inputs; };
  agents = import "${root}/adapters/agents.nix" { inherit root pkgs inputs; };
in
import "${root}/apps/harness-dry-run" {
  inherit pkgs;
  inherit (claude) kategory;
  inherit (agents.state) harnessEval;
  claude-code = claude.factory.unwrapped;
}
