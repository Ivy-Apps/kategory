# The checks of what agents receive, over every flavor of both backends:
# - `lock`: contexts.lock against what each flavor installs;
# - `claude-delivery`, `opencode-delivery`: what each client really sends.
{
  root,
  pkgs,
  inputs,
}:

let
  bind = adapter: import "${root}/adapters/${adapter}.nix" { inherit root pkgs inputs; };
  agents = bind "agents";
  claude-code = bind "claude-code";
  opencode = bind "opencode";
  # The flake's own package, as adapters/agents.nix takes olog.
  inherit (inputs.self.packages.${pkgs.stdenv.hostPlatform.system}) agent-context;
  manifest = agents.manifest [
    claude-code.flavors
    opencode.flavors
  ];
in
{
  lock = agent-context.check {
    inherit manifest;
    inherit (agents) fenceFixture;
  };
  claude-delivery = agent-context.delivery (
    claude-code.delivery
    // {
      client = "claude";
      inherit manifest;
    }
  );
  opencode-delivery = agent-context.delivery (
    opencode.delivery
    // {
      client = "opencode";
      inherit manifest;
    }
  );
}
