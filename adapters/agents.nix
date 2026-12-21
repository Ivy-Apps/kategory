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

let
  haskell = import "${root}/programs/haskell" { inherit pkgs; };
in
import "${root}/programs/agents" {
  inherit
    pkgs
    lib
    secrets
    profiles
    haskell
    ;
  inherit (import "${root}/programs/playwright" { inherit pkgs; }) qa;
  shellCheck = import "${root}/programs/shell-check" { inherit pkgs; };
  olog = import "${root}/programs/olog" { inherit pkgs haskell; };
}
