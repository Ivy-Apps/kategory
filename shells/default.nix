# What `just check` and the other repo recipes need beyond nix itself, so
# `nix develop -c just check` works in a fresh checkout. CI runs its checks in
# this shell too, so the two cannot drift. Plus every tool the tech checks run,
# see programs/tech-checks/tools.nix. vale-house is here so prose edits get
# the house lint in the shell. yq-go reads check.yml's matrix for `just tech
# rest`: CI's runner image ships its own yq, so CI would not miss it.
{ pkgs, inputs }:
let
  techTools = import ../programs/tech-checks/tools.nix { inherit pkgs; };
  deslop = inputs.deslop.packages.${pkgs.stdenv.hostPlatform.system};
in
pkgs.mkShell {
  packages =
    with pkgs;
    [
      just
      statix
      deadnix
      pnpm
      yq-go
      (import ../programs/agents/vale { inherit pkgs; })
    ]
    # Deslop's flake builds no package on x86_64-darwin; that shell goes
    # without `just architecture`.
    ++ lib.optionals (deslop ? deslop) [ deslop.deslop ]
    ++ builtins.attrValues techTools;
}
