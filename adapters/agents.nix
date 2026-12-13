{
  root,
  pkgs,
  lib ? pkgs.lib,
  # name -> decrypted-file path, for the secrets THIS host provides.
  secrets ? { },
  # `{ local, factory }` profile lists: see programs/agents.
  profiles ? { },
  # Callers pass `inputs`; no `flake = false` skill source uses it today.
  ...
}:

import "${root}/programs/agents" {
  inherit
    pkgs
    lib
    secrets
    profiles
    ;
  inherit (import "${root}/programs/playwright" { inherit pkgs; }) qa;
  haskell = import "${root}/programs/haskell" { inherit pkgs; };
  shellCheck = import "${root}/programs/shell-check" { inherit pkgs; };
}
