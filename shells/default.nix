# What `just check` and the other repo recipes need beyond nix itself, so
# `nix develop -c just check` works in a fresh checkout. CI runs its checks in
# this shell too, so the two cannot drift. Plus every tool the tech checks run,
# see tools/tech-checks/tools.nix. vale-house is here so prose edits get
# the house lint in the shell. yq-go reads check.yml's matrix for `just tech
# rest` and Deslop's baseline for `just architecture`: CI's runner image ships
# its own yq, so CI would not miss it. ripgrep is what our instructions tell an
# agent to search with.
{
  pkgs,
  inputs,
  vale-house,
}:
let
  techTools = (import ../tools/tech-checks { inherit pkgs; }).tools;
  shellCheck = import ../tools/shell-check { inherit pkgs; };
  # Not the kernel's package: a kernel that does not build must never lock
  # anyone out of this shell, and most users of it need no kernel.
  rulesCheck = shellCheck.writeShellApplication {
    name = "rules-check";
    text = ''exec nix run .#rules-check -- "$@"'';
  };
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
      ripgrep
      vale-house
      rulesCheck
    ]
    # Deslop's flake builds no package on x86_64-darwin; that shell goes
    # without `just architecture`.
    ++ lib.optionals (deslop ? deslop) [ deslop.deslop ]
    ++ builtins.attrValues techTools;
}
