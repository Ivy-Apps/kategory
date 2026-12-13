{
  root,
  pkgs,
  lib ? pkgs.lib,
  # name -> decrypted-file path, for the secrets THIS host provides.
  secrets ? { },
  # `{ local, factory }` profile lists: see programs/agents.
  profiles ? { },
  # This flake's inputs: the `flake = false` skill sources come from it.
  inputs,
  ...
}:

import "${root}/programs/agents" {
  inherit
    pkgs
    lib
    secrets
    profiles
    ;
  externalSrcs.vision = inputs.vision-skills;
  inherit (import "${root}/programs/playwright" { inherit pkgs; }) qa;
  haskell = import "${root}/programs/haskell" { inherit pkgs; };
  shellCheck = import "${root}/programs/shell-check" { inherit pkgs; };
}
