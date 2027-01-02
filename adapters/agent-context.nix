# The checks of what agents receive, over every flavor of each client:
# - `lock`: contexts.lock against what each flavor installs;
# - `<client>-delivery`: what each client really sends.
{
  root,
  pkgs,
  inputs,
}:

let
  inherit (pkgs) lib;

  bind = adapter: import "${root}/adapters/${adapter}.nix" { inherit root pkgs inputs; };
  agents = bind "agents";
  # Client -> its backend. agent-context knows each client by this name.
  clients = {
    claude = bind "claude-code";
    opencode = bind "opencode";
    antigravity = bind "antigravity";
  };
  # The flake's own package, as adapters/agents.nix takes olog.
  inherit (inputs.self.packages.${pkgs.stdenv.hostPlatform.system}) agent-context;
  clientOf = lib.concatMapAttrs (
    client: backend: lib.mapAttrs (_: _: client) backend.flavors
  ) clients;
  # `agents.manifest` knows no client, so each flavor gets its own here.
  manifest =
    let
      built = agents.manifest (lib.mapAttrsToList (_: backend: backend.flavors) clients);
    in
    built
    // {
      installed = lib.mapAttrs (
        flavor: install: install // { client = clientOf.${flavor}; }
      ) built.installed;
    };
  delivery =
    client: backend: agent-context.delivery (backend.delivery // { inherit client manifest; });
in
{
  lock = agent-context.check {
    inherit manifest;
    inherit (agents) fenceFixture;
  };
}
// lib.mapAttrs' (
  client: backend: lib.nameValuePair "${client}-delivery" (delivery client backend)
) clients
