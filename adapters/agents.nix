{
  root,
  pkgs,
  lib ? pkgs.lib,
  # name -> decrypted-file path, for the secrets THIS host provides.
  secrets ? { },
  # `{ local, factory }` profile lists: see programs/agents.
  profiles ? { },
  inputs,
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
  # The flake's own package: olog is built in one place, flake.nix's ologOf.
  inherit (inputs.self.packages.${pkgs.stdenv.hostPlatform.system}) olog;
}
