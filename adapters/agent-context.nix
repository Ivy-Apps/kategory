# checks.agent-context: contexts.lock against what every flavor of both
# backends installs.
{
  root,
  pkgs,
  inputs,
}:

let
  bind = adapter: import "${root}/adapters/${adapter}.nix" { inherit root pkgs inputs; };
  agents = bind "agents";
in
# The flake's own package, as adapters/agents.nix takes olog.
inputs.self.packages.${pkgs.stdenv.hostPlatform.system}.agent-context.check {
  manifest = agents.manifest [
    (bind "claude-code").flavors
    (bind "opencode").flavors
  ];
  inherit (agents) fenceFixture;
  inherit (agents.skills) frontmatter;
}
